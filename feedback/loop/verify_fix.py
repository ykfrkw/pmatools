"""Step 4b. Run the tests on the repair in a fresh checkout, without any model.

The new test has to fail without the change to the source and pass with it, and
every test that was there before has to pass.
"""

import argparse
import shutil
import tempfile
from pathlib import Path

from check_patch import git
from common import load_tool
from fix_report import new_test_command, new_test_path, run_in_container, written_suite


def verify(repo, tool, issue, run):
    """Reasons to stop. `run(folder, command)` returns `(passed, output)`."""
    suite = written_suite(repo, tool, issue)
    if suite is None:
        return ["needs_exactly_one_new_test"]
    command = new_test_command(tool, suite, issue)
    test_file = new_test_path(tool, suite, issue)

    with tempfile.TemporaryDirectory() as folder:
        before = Path(folder) / "before"
        shutil.copytree(repo, before, symlinks=True)
        git(before, "reset", "--quiet", "--hard", "HEAD")
        shutil.copyfile(Path(repo) / test_file, before / test_file)
        passed, output = run(before, command)
        print("== new test, before the change ==", output, sep="\n")
        if passed:
            return ["new_test_passes_without_the_change"]

    problems = []
    for name, one in [("new_test", command), *(("all_tests", c) for c in tool["run_all_tests"])]:
        passed, output = run(repo, one)
        print(f"== {name}, after the change ==", output, sep="\n")
        if not passed:
            problems.append(f"{name}_failed")
    return problems


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--tool", required=True)
    parser.add_argument("--issue", required=True, type=int)
    parser.add_argument("--repo", required=True, type=Path)
    parser.add_argument("--image", required=True)
    args = parser.parse_args()
    problems = verify(args.repo, load_tool(args.tool), args.issue,
                      lambda folder, command: run_in_container(folder, args.image, command))
    if problems:
        raise SystemExit("\n".join(problems))


if __name__ == "__main__":
    main()
