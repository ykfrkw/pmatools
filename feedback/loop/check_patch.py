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
# What a repair of a calculation, a table or a screen does not need. A tripwire for the
# maintainer's attention, not a proof: R offers more ways to hide a call than a list can
# name. The container and the person who merges are what holds.
#
# Names that are refused wherever they stand, called or handed over (`lapply(x, system)`).
FORBIDDEN_NAMES = re.compile(
    r"(?<![\w.$@])(system2?|shell\.exec|pipe|download\.file|socketConnection|url|gzcon|browseURL|"
    r"Sys\.(getenv|setenv|unsetenv|chmod)|eval|evalq|eval_tidy|eval_bare|str2lang|str2expression|parse|parse_exprs?|"
    r"parse_quo|sys\.source|getFromNamespace|getAnywhere|match\.fun|dyn\.load|library\.dynam|\.Call|\.External2?|\.C|"
    r"install\.packages|install_github|unlink|reg\.finalizer|setwd|writeBin|includeScript|includeHTML)(?![\w.=]|\s*=[^=])|"
    r"\b(processx|callr|httr2?|curl|RCurl|remotes|devtools|gert|gh|reticulate|Rcpp)::"
)
# Names that are ordinary words or arguments, refused only as calls.
FORBIDDEN_CALLS = re.compile(
    r"(?<![\w.])(shell|source|get|mget|get0|exec|options|HTML|file|"
    r"file\.(remove|rename|copy|append)|skip(?!_if_not_installed)\w*)\s*\("
)
FORBIDDEN_STRINGS = re.compile(
    r"^(system2?|shell|eval|parse|source)$|https?:|^//|ftp:|<\s*(script|iframe|img|object|embed)|\bon\w+\s*=|"
    r"~/|Rprofile|Renviron|^/(etc|proc|home|root|usr|var)\b|\.\./\.\.", re.I)
R_TOKENS = re.compile(r"\"(?:[^\"\\]|\\.)*\"|'(?:[^'\\]|\\.)*'|#.*")


def find_forbidden(line):
    """The first thing in one added line of R that a repair does not need, or None."""
    strings = []

    def set_aside(match):
        if not match.group(0).startswith("#"):
            strings.append(match.group(0)[1:-1])
            return " \"\" "
        return ""

    code = R_TOKENS.sub(set_aside, line).replace("`", "")
    hit = FORBIDDEN_NAMES.search(code) or FORBIDDEN_CALLS.search(code)
    if hit:
        return hit.group(0).strip(" (")
    return next((text[:60] for text in strings if FORBIDDEN_STRINGS.search(text)), None)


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
        forbidden = find_forbidden(line)
        if forbidden:
            problems.append(f"call_not_allowed: {forbidden}")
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
