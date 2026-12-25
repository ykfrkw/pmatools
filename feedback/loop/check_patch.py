"""Step 4a. Decide by plain rules whether a repair may become a draft.

Runs in a fresh checkout to which the patch was applied and staged. It runs once
before the tests and once more in the step that can write to the repository.
"""

import argparse
import re
import subprocess
from pathlib import Path

from common import HIDDEN_CHARS, load_tool
from fix_report import is_editable, new_test_path

MAX_CHANGED_LINES = 400
# Calls that a repair of a calculation, a table or a screen does not need.
FORBIDDEN_CALLS = re.compile(
    r"(?<![\w.])(system2?|shell|shell\.exec|pipe|download\.file|url|curl\w*|socketConnection|"
    r"browseURL|Sys\.(getenv|setenv|unsetenv|chmod)|eval|evalq|str2lang|str2expression|parse|source|sys\.source|"
    r"get|mget|dyn\.load|library\.dynam|\.Call|\.External2?|\.C|"
    r"install\.packages|install_github|loadNamespace|unlink|file\.(remove|rename|copy|append)|"
    r"write(Lines|RDS|\.csv)?|saveRDS|setwd|options|reg\.finalizer|match\.fun|skip\w*)[`\"']?\s*\(|"
    r"\bdo\.call\s*\(\s*[\"']|"
    r"\b(processx|callr|httr2?|curl|RCurl|remotes|devtools|gert|gh|reticulate|Rcpp)::"
)


def git(repo, *args):
    done = subprocess.run(["git", "-C", str(repo), *args], capture_output=True, text=True, check=True)
    return done.stdout


def find_patch_problems(repo, tool, issue):
    """Reasons why the staged change must not go on. An empty list means it may."""
    allowed_new = {new_test_path(tool, suite, issue) for suite in tool["new_test"]}
    problems, added = [], []
    for entry in git(repo, "diff", "--cached", "--raw", "--no-renames", "-z", "HEAD").split("\0:"):
        parts = entry.lstrip(":").rstrip("\0").split("\0")
        if len(parts) != 2:
            continue
        old_mode, new_mode, _, _, status = parts[0].split(" ")
        path = parts[1]
        if status == "A" and path in allowed_new and new_mode == "100644":
            added.append(path)
        elif status != "M" or not is_editable(path, tool):
            problems.append(f"file_not_allowed: {path}")
        elif old_mode != new_mode:
            problems.append(f"mode_changed: {path}")
    if len(added) != 1:
        problems.append("needs_exactly_one_new_test")

    changed = 0
    for line in git(repo, "diff", "--cached", "--numstat", "--no-renames", "HEAD").splitlines():
        plus, minus, _ = line.split("\t", 2)
        if plus == "-":
            problems.append("binary_change")
        else:
            changed += int(plus) + int(minus)
    if changed > MAX_CHANGED_LINES:
        problems.append("too_many_lines")
    if changed == 0:
        problems.append("nothing_changed")

    for line in added_lines(git(repo, "diff", "--cached", "--unified=0", "--no-renames", "HEAD")):
        if HIDDEN_CHARS.search(line):
            problems.append("hidden_characters")
        call = FORBIDDEN_CALLS.search(line)
        if call:
            problems.append(f"call_not_allowed: {call.group(0).strip()}")
    return list(dict.fromkeys(problems))


def added_lines(diff):
    """Added lines of a diff. "+++ x" is a file name only above the first hunk: inside
    one it is an added line that starts with "++", which is valid R."""
    in_hunk = False
    for line in diff.split("\n"):
        if line.startswith("diff --git "):
            in_hunk = False
        elif line.startswith("@@ "):
            in_hunk = True
        elif in_hunk and line.startswith("+"):
            yield line[1:]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--tool", required=True)
    parser.add_argument("--issue", required=True, type=int)
    parser.add_argument("--repo", required=True, type=Path)
    args = parser.parse_args()
    problems = find_patch_problems(args.repo, load_tool(args.tool), args.issue)
    if problems:
        raise SystemExit("\n".join(problems))
    print("The change stays inside its limits.")


if __name__ == "__main__":
    main()
