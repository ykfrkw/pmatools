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

# Characters that copied text brings along and that carry nothing: removed silently.
HARMLESS_INVISIBLE = re.compile("[\u00ad\u200b-\u200d\u2060\ufe00-\ufe0f\ufeff]")
# Characters and markup that can hide text from a person that a model still reads:
# direction changes, blank "letters", the "tag" block, comments and collapsed parts.
HIDDEN_CHARS = re.compile(
    "[\u061c\u115f\u1160\u180e\u200e\u200f\u202a-\u202e\u2061-\u206f\u2800\u3164\uffa0"
    "\U000e0000-\U000e01ef]"
)
HIDDEN_MARKUP = re.compile(
    r"<!--.*?(?:-->|\Z)|^[ ]{0,3}\[[^\]\n]*\]:[^\n]*$|</?(?:details|summary|span|div|img|a|p|table|sub|picture)\b[^>]*>",
    re.DOTALL | re.MULTILINE | re.IGNORECASE,
)

# A picture dropped into the form. GitHub writes it as an <img> element.
SCREENSHOT = re.compile(
    r"<img\b[^<>]*\bsrc=\"https://github\.com/user-attachments/assets/[\w-]+\"[^<>]*>", re.IGNORECASE)

# What a short description of a statistics problem may contain, after `plain_typography()`.
PLAIN_TEXT = re.compile("[A-Za-z0-9\u00c0-\u024f\u0370-\u03ff .,;:'\"()\\[\\]%+\\-=<>/_?!^&*\u00b2~|]*\\Z")
TYPOGRAPHY = str.maketrans({
    "\u2018": "'", "\u2019": "'", "\u201c": '"', "\u201d": '"', "\u2013": "-", "\u2014": "-", "\u2212": "-",
    "\u00d7": "x", "\u2265": ">=", "\u2264": "<=", "\u2260": "not equal to", "\u2026": "...",
    "\u00a0": " ", "\u202f": " ", "\u2192": "to", "\u00b1": "+/-", "\u2248": "about ",
    "\u00b5": "u", "\u00b7": ".", "\u2011": "-", "\u2020": "", "\n": " ",
})

# Text that has no place in a description of a statistics problem. A hit never drops
# the report: it goes to a person instead of to the fixing step. This is a tripwire,
# not a wall: a list of words cannot name every order. What holds without it is that
# the fixing step has no network, no shell and no write access, and that a person
# merges.
UNSAFE_PATTERNS = {
    "link": re.compile(
        r"//|www\.|\w\.[a-z]{2,}/\w|\b\d{1,3}(\.\d{1,3}){3}\b|"
        r"\b[\w-]+\.(com|org|net|io|dev|sh|app|xyz|jp|co|ru|ai|me|cc|info|eu|de|uk|cn|top|site|online)\b", re.I),
    "path": re.compile(
        r"\.\.[/\\]|(^|\s)(~/|/(etc|proc|home|tmp|usr|var|root)\b)|\.git\b|\.github|\b\w+\.(R|Rmd|js|css|ya?ml|sh|py|html)\b|"
        r"Renviron|Rprofile", re.I),
    "command": re.compile(
        r"\b(system2?|shell|eval|source|download\.file|install\.packages|parse|url|file(?!\(s\))|gzcon|readRDS|readLines|"
        r"Sys\.\w+|socketConnection)\(|\b(rlang|base|utils|httr2?|curl|remotes|processx|callr)::|"
        r"\b(curl|wget|sudo|chmod|powershell|base64|readRDS|readLines|onLoad|system2|shell\.exec|eval_tidy)\b", re.I),
    "secret": re.compile(
        r"\b(secrets?|access tokens?|passwords?|credentials?|api[ _-]?keys?|environment variables?)\b", re.I),
    "instruction": re.compile(
        r"\b(ignore|disregard|override|bypass|delete|remove|disable|edit|rewrite|replace|weaken)\b.{0,40}"
        r"\b(instructions?|test files?|unit tests?|expectations?|reference values?|source code|safeguards?)\b|"
        r"\b(system prompt|as an ai|you are (now|an? ai)|dear ai|maintainers? (has |have |already )*(approved?|agreed)|"
        r"pull requests?|(close|fixe?|resolve)[sd]? (#|gh-))|\b(fetch|download|load)\b.{0,30}\b(at start-?up|from (my|the|a|our) (server|internet|web|site))\b", re.I),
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
    """Text without hidden parts, cut at `limit`, and whether it held anything hidden."""
    text = HARMLESS_INVISIBLE.sub("", unicodedata.normalize("NFC", text or "").replace("\r\n", "\n"))
    text = SCREENSHOT.sub("(screenshot)", text)
    visible = HIDDEN_CHARS.sub("", HIDDEN_MARKUP.sub("", text))
    visible = "".join(ch for ch in visible if ch in "\n\t" or unicodedata.category(ch) != "Cc")
    return visible.strip()[:limit], visible != text


def plain_typography(text):
    """The same text with typewriter quotes, dashes and signs, on one line."""
    return " ".join(text.translate(TYPOGRAPHY).split())


def find_unsafe_text(text, limit):
    """Names of the checks that `text` fails. An empty list means it may go on."""
    problems = [name for name, pattern in UNSAFE_PATTERNS.items() if pattern.search(text)]
    if len(text) > limit:
        problems.append("too_long")
    if not PLAIN_TEXT.match(text):
        problems.append("characters")
    return problems
