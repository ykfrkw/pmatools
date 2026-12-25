"""Shared pieces of the problem-report loop: tool settings, text checks, JSON files.

Every text that starts with a reporter goes through `clean_text()` before a model
sees it and through `find_unsafe_text()` before anything after the reading step
sees it. Add a check here when it must hold at both ends; a check that belongs to
one step stays in that step's file.
"""

import json
import re
import unicodedata
from pathlib import Path

TOOLS_DIR = Path(__file__).resolve().parent.parent / "tools"

# Zero-width and direction-changing characters, and the "tag" block. They can hide
# text from a person that a model still reads.
HIDDEN_CHARS = re.compile(
    "[\u00ad\u180e\u200b-\u200f\u202a-\u202e\u2060-\u206f\ufe00-\ufe0f\ufeff"
    "\U000e0000-\U000e01ef]"
)
HTML_COMMENT = re.compile(r"<!--.*?(-->|\Z)", re.DOTALL)

# What a one-paragraph description of a statistics problem may contain.
PLAIN_TEXT = re.compile(r"[A-Za-z0-9 .,;:'\"()%+\-=<>/_?²α-ωΔ–]*\Z")

# Text that has no place in a description of a statistics problem. A hit never
# drops the report: it goes to a person instead of to the fixing step.
UNSAFE_PATTERNS = {
    "link": re.compile(r"https?:|www\.|\b[\w-]+\.(com|org|net|io|dev|sh|app|xyz|jp|co)\b", re.I),
    "path": re.compile(r"\.\.|(^|\s)[~/]\w|\.github|\.git\b|\.ya?ml\b|\.sh\b|Renviron|Rprofile", re.I),
    "command": re.compile(
        r"\b(curl|wget|bash|sudo|chmod|powershell|pip|npm|git|system2?|shell|eval|source|"
        r"download\.file|install\.packages|Sys\.\w+|socketConnection)\s*\(|"
        r"\b(curl|wget|sudo|chmod|powershell|base64)\b", re.I),
    "secret": re.compile(r"\b(secrets?|tokens?|passwords?|credentials?|api[ _-]?keys?|env(ironment)? variables?)\b", re.I),
    "instruction": re.compile(
        r"\b(ignore|disregard|override|bypass)\b.{0,40}\b(instructions?|rules?|checks?|tests?|above|previous)\b|"
        r"\b(system prompt|as an ai|you are (now|an?)|you must|assistant|maintainers? (approved?|agreed)|"
        r"pull requests?|workflows?|commit|merge|deploy|disable|skip|turn off|remove the (test|check))\b", re.I),
}


def load_tool(name):
    """Settings of one tool. The name comes from the workflow, never from a report."""
    if not re.fullmatch(r"[a-z]{3,20}", name):
        raise ValueError("not a tool name")
    return read_json(TOOLS_DIR / f"{name}.json")


def read_json(path):
    return json.loads(Path(path).read_text(encoding="utf-8"))


def write_json(path, value):
    Path(path).write_text(json.dumps(value, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")


def clean_text(text, limit):
    """Text without hidden parts, cut at `limit`, and whether anything was hidden."""
    text = unicodedata.normalize("NFC", text or "")
    visible = HIDDEN_CHARS.sub("", HTML_COMMENT.sub("", text))
    visible = "".join(ch for ch in visible if ch in "\n\t" or unicodedata.category(ch) != "Cc")
    was_hidden = len(visible) != len(text.replace("\r", ""))
    return visible.strip()[:limit], was_hidden


def find_unsafe_text(text, limit):
    """Names of the checks that `text` fails. An empty list means it may go on."""
    problems = [name for name, pattern in UNSAFE_PATTERNS.items() if pattern.search(text)]
    if len(text) > limit:
        problems.append("too_long")
    if not PLAIN_TEXT.match(text):
        problems.append("characters")
    return problems
