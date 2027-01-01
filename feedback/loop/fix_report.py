"""Step 3. A model repairs the problem in a copy of the repository.

The model has the tools defined in `build_tools()` and no others: read, search and
edit inside the copy, write one new test, run the tests. It has no shell and no
network. R code runs in a container without network and without this process's
credentials (`run_in_container`), because R code written by a model is as
untrusted as the report behind it.

Reads:  brief.json, data.csv, the repository copy.
Writes: note.json (outcome, cause, change). The edits stay in the copy.
"""

import argparse
import fnmatch
import json
import subprocess
import uuid
from pathlib import Path

from common import load_tool, read_json, write_json

HERE = Path(__file__).resolve().parent
MODEL = "claude-opus-5-6"
MAX_TOKENS = 32000
MAX_TURNS = 40
MAX_ANSWER_CHARS = 20_000
TEST_SECONDS = 1500


class RefusedAccess(ValueError):
    """A path outside of what the step may read or change."""


def resolve_inside(repo, relative):
    """The real path of a repository file. Follows links before it decides."""
    repo = Path(repo).resolve()
    path = (repo / relative).resolve()
    if path != repo and repo not in path.parents:
        raise RefusedAccess("outside the repository")
    if any(part.startswith(".") for part in path.relative_to(repo).parts):
        raise RefusedAccess("hidden files are not available")
    return path


def is_editable(relative, tool):
    folder, _, name = relative.rpartition("/")
    return any(folder == pattern.rpartition("/")[0] and fnmatch.fnmatchcase(name, pattern.rpartition("/")[2])
               for pattern in tool["may_edit"])


def new_test_path(tool, suite, issue):
    return tool["new_test"][suite].format(issue=int(issue))


def run_in_container(repo, image, command, seconds=TEST_SECONDS):
    """`(passed, output)` of one command in a container without network or credentials."""
    name = f"report-tests-{uuid.uuid4().hex}"
    argv = ["docker", "run", "--rm", "--name", name, "--network", "none", "--cap-drop", "ALL",
            "--security-opt", "no-new-privileges", "--memory", "6g", "--pids-limit", "512",
            "--volume", f"{Path(repo).resolve()}:/work:ro", "--tmpfs", "/copy:exec,size=2g",
            "--env", "HOME=/tmp", image,
            "sh", "-c", 'cp -r /work/. /copy/ && cd /copy && exec "$@"', "sh", *command]
    try:
        done = subprocess.run(argv, capture_output=True, encoding="utf-8", errors="replace", timeout=seconds, check=False)
    except subprocess.TimeoutExpired:
        subprocess.run(["docker", "kill", name], capture_output=True, check=False)
        return False, "The tests did not finish in time."
    return done.returncode == 0, (done.stdout + done.stderr)[-MAX_ANSWER_CHARS:]


def new_test_command(tool, suite, issue):
    path = new_test_path(tool, suite, issue)
    return [part.replace("{test}", path) for part in tool["run_one_test"][suite]]


def build_tools(repo, tool, brief, data_path, run, find_problems):
    """The model's tools as plain functions, and the dict the outcome ends up in.

    `run(command)` returns `(passed, output)`. `find_problems()` lists the limits that
    the edits break, so that the model hears of them while it can still act.
    """
    repo = Path(repo).resolve()
    issue = brief["issue"]
    outcome = {}
    tested = {"new": False, "all": False}  # passed since the last edit

    def list_files(folder: str) -> str:
        """List the files of one folder of the repository.

        Args:
            folder: Folder relative to the repository root, such as "R". "." is the root.
        """
        path = resolve_inside(repo, folder)
        if not path.is_dir():
            return "No such folder."
        names = sorted(p.name + ("/" if p.is_dir() else "") for p in path.iterdir() if not p.name.startswith("."))
        return "\n".join(names)[:MAX_ANSWER_CHARS]

    def read_file(file: str, first_line: int, last_line: int) -> str:
        """Read lines of one text file, with line numbers.

        Args:
            file: File relative to the repository root.
            first_line: First line, counted from 1.
            last_line: Last line. At most 600 lines are returned.
        """
        path = resolve_inside(repo, file)
        if not path.is_file():
            return "No such file."
        lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
        first = max(first_line, 1)
        chosen = lines[first - 1:min(last_line, first + 599)]
        return "\n".join(f"{n}\t{line}" for n, line in enumerate(chosen, start=first))[:MAX_ANSWER_CHARS]

    def search(text: str, folder: str) -> str:
        """Find lines that contain a text, exactly as written.

        Args:
            text: Text to look for. Not a pattern.
            folder: Folder relative to the repository root, searched with its subfolders.
        """
        root = resolve_inside(repo, folder)
        hits = []
        for path in sorted(root.rglob("*")):
            relative = path.relative_to(repo)
            if any(part.startswith(".") for part in relative.parts) or path.is_symlink() or not path.is_file():
                continue
            if path.suffix not in {".R", ".md", ".Rd", ".js", ".css", ".tpl", ".csv"}:
                continue
            for number, line in enumerate(path.read_text(encoding="utf-8", errors="replace").splitlines(), start=1):
                if text in line:
                    hits.append(f"{relative.as_posix()}:{number}: {line.strip()[:200]}")
                    if len(hits) == 100:
                        return "\n".join(hits) + "\nMore than 100 hits. Search for a longer text."
        return "\n".join(hits) or "No hits."

    def replace_text(file: str, old: str, new: str) -> str:
        """Replace one passage in a source file.

        Args:
            file: File relative to the repository root.
            old: The passage as it stands now. It must occur exactly once.
            new: The passage that takes its place.
        """
        path = resolve_inside(repo, file)
        relative = path.relative_to(repo).as_posix()
        if not is_editable(relative, tool) or not path.is_file():
            raise RefusedAccess(f"only these files can be changed: {', '.join(tool['may_edit'])}")
        content = path.read_text(encoding="utf-8")
        if not old or content.count(old) != 1:
            return f"Nothing changed: the passage occurs {content.count(old) if old else 0} times."
        path.write_text(content.replace(old, new), encoding="utf-8")
        tested.update(new=False, all=False)
        return "Changed."

    def write_test(suite: str, content: str) -> str:
        """Write the one new test file. Calling it again replaces the file.

        Args:
            suite: One of the suites named in the task.
            content: The whole R test file.
        """
        if suite not in tool["new_test"]:
            return f"Suites: {', '.join(tool['new_test'])}"
        for other in tool["new_test"]:
            resolve_inside(repo, new_test_path(tool, other, issue)).unlink(missing_ok=True)
        path = resolve_inside(repo, new_test_path(tool, suite, issue))
        path.write_text(content.rstrip("\n") + "\n", encoding="utf-8")
        tested.update(new=False, all=False)
        return f"Written: {new_test_path(tool, suite, issue)}"

    def run_tests(which: str) -> str:
        """Run tests and return their output.

        Args:
            which: "new" for the new test file, "all" for every test of the repository.
        """
        if which == "all":
            results = [run(command) for command in tool["run_all_tests"]]
        else:
            suite = written_suite(repo, tool, issue)
            if suite is None:
                return "There is no new test yet."
            results = [run(new_test_command(tool, suite, issue))]
        tested["all" if which == "all" else "new"] = all(passed for passed, _ in results)
        verdict = "PASSED" if all(passed for passed, _ in results) else "FAILED"
        return f"{verdict}\n" + "\n".join(output for _, output in results)[-MAX_ANSWER_CHARS:]

    def read_reported_data() -> str:
        """Read the table attached to the report, with neutral labels."""
        if data_path is None or not Path(data_path).is_file():
            return "No table was attached."
        return Path(data_path).read_text(encoding="utf-8")[:MAX_ANSWER_CHARS]

    def finish(cause: str, change: str) -> str:
        """Hand the repair over. Call it once, after the tests have passed.

        Args:
            cause: Why the program was wrong, in at most three plain sentences. No code, links or file names.
            change: What you changed and which results of users change, in the same way.
        """
        problems = find_problems()
        problems += [f"tests_not_passed_since_the_last_edit: {which}" for which, passed in tested.items() if not passed]
        if problems:
            return "Not handed over. The change breaks these limits:\n" + "\n".join(problems)
        outcome.update(result="fixed", cause=cause, change=change)
        return "Handed over. Stop here."

    def give_up(reason: str) -> str:
        """Stop without a repair, because the program is right or the cause is unclear.

        Args:
            reason: Why, in at most three plain sentences.
        """
        outcome.update(result="not_fixed", cause=reason, change="")
        return "Noted. Stop here."

    functions = [list_files, read_file, search, replace_text, write_test, run_tests,
                 read_reported_data, finish, give_up]
    return functions, outcome


def written_suite(repo, tool, issue):
    """The suite that holds the new test, or None."""
    found = [suite for suite in tool["new_test"] if (Path(repo) / new_test_path(tool, suite, issue)).is_file()]
    return found[0] if len(found) == 1 else None


def build_task(brief, tool):
    encoded = json.dumps(brief, ensure_ascii=False, indent=1).replace("<", "\\u003c")
    return (f"<brief>\n{encoded}\n</brief>\n\n"
            f"Files you may change: {', '.join(tool['may_edit'])}\n"
            f"Suites for the new test: {', '.join(tool['new_test'])}")


def fix_report(brief, tool, repo, data_path, client, run, find_problems):
    from anthropic import beta_tool

    functions, outcome = build_tools(repo, tool, brief, data_path, run, find_problems)
    runner = client.beta.messages.tool_runner(
        model=MODEL,
        max_tokens=MAX_TOKENS,
        max_iterations=MAX_TURNS,
        system=(HERE.parent / "prompts" / "fix.md").read_text(encoding="utf-8"),
        output_config={"effort": "high"},
        cache_control={"type": "ephemeral"},
        tools=[beta_tool(function) for function in functions],
        messages=[{"role": "user", "content": build_task(brief, tool)}],
        stream=True,
    )
    runner.until_done()
    return outcome or {"result": "not_fixed", "cause": "The step ended without a result.", "change": ""}


def main():
    import anthropic
    from check_patch import find_patch_problems, git
    from draft_text import explain

    parser = argparse.ArgumentParser()
    parser.add_argument("--tool", required=True)
    parser.add_argument("--brief", required=True)
    parser.add_argument("--data")
    parser.add_argument("--repo", required=True)
    parser.add_argument("--image", required=True)
    parser.add_argument("--out", required=True)
    parser.add_argument("--summary", help="file that the outcome is added to, for the maintainer")
    args = parser.parse_args()
    brief = read_json(args.brief)
    if brief["status"] != "ready":
        raise SystemExit("The brief is on hold.")
    tool = load_tool(args.tool)

    def find_problems():
        git(args.repo, "add", "--all")
        return find_patch_problems(args.repo, tool, brief["issue"])

    note = fix_report(brief, tool, args.repo, args.data, anthropic.Anthropic(),
                      lambda command: run_in_container(args.repo, args.image, command), find_problems)
    write_json(args.out, note)
    if args.summary:
        text = explain(note["cause"])
        with open(args.summary, "a", encoding="utf-8") as summary:
            summary.write(f"### Repair: {note['result']}\n```text\n{text}\n```\n")
    print(f"result={note['result']}")


if __name__ == "__main__":
    main()
