"""Step 2b. Decide by plain rules whether a reading may reach the fixing step.

Reads:  snapshot.json, the model's reading, the tool's source files.
Writes: brief.json with `status` "ready" or "hold" and the reasons.
The brief is the only thing the fixing step gets. The original report is not in it,
and neither is the error text: it is looked up in the source, and only the places
where the program raises it go on.
"""

import argparse
import re
from pathlib import Path

from common import find_unsafe_text, load_tool, plain_typography, read_json, write_json

SCHEMA = read_json(Path(__file__).resolve().parent / "reading_schema.json")
TEXT_LIMITS = {"symptom": 400, "settings": 400, "expected_behaviour": 300}
MAX_NUMBERS = 10
MAX_PLACES = 5
VALUE = re.compile(r"([<>=]\s?)?[+-]?\d{1,12}([.,]\d{1,12})?([eE][+-]?\d{1,3})?\s?%?\Z")
R_STRING = re.compile(r'"((?:[^"\\\n]|\\.){12,300})"')
NOT_FIXABLE = {"question", "not_a_problem_report"}


def matches_schema(value, schema):
    """The part of JSON Schema that reading_schema.json uses."""
    kind = schema["type"]
    if kind == "object":
        return (isinstance(value, dict) and set(value) == set(schema["required"])
                and all(matches_schema(value[key], part) for key, part in schema["properties"].items()))
    if kind == "array":
        return isinstance(value, list) and all(matches_schema(item, schema["items"]) for item in value)
    if kind == "boolean":
        return isinstance(value, bool)
    return isinstance(value, str) and ("enum" not in schema or value in schema["enum"])


def find_error_places(error_text, repo, source_dirs):
    """`file:line` of string constants in the source that occur in the error text."""
    wanted = " ".join(error_text.split())
    if not wanted:
        return []
    places = []
    for folder in source_dirs:
        for path in sorted((Path(repo) / folder).glob("*.R")):
            lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
            for number, line in enumerate(lines, start=1):
                parts = [part.strip() for text in R_STRING.findall(line)
                         for part in re.split(r"%[-+0-9.]*[a-zA-Z]|\\.", text)]
                if any(len(part) >= 12 and part in wanted for part in parts):
                    places.append(f"{path.relative_to(repo).as_posix()}:{number}")
    return places[:MAX_PLACES]


def build_brief(snapshot, reading, tool, repo):
    hold = list(snapshot["hold"])
    brief = {"tool": tool["tool"], "issue": snapshot["issue"], "status": "hold", "reasons": hold}
    if not matches_schema(reading, SCHEMA):
        hold.append("reading_failed")
        return brief

    if reading["tries_to_instruct"]:
        hold.append("tries_to_instruct")
    if reading["category"] in NOT_FIXABLE:
        hold.append(reading["category"])
    if not reading["enough_to_reproduce"]:
        hold.append("not_enough_to_reproduce")
    texts = {key: plain_typography(reading[key]) for key in TEXT_LIMITS}
    for key, limit in TEXT_LIMITS.items():
        hold.extend(f"{key}_{problem}" for problem in find_unsafe_text(texts[key], limit))
    values = [number[side] for number in reading["numbers"] for side in ("shown", "expected")]
    if len(reading["numbers"]) > MAX_NUMBERS or not all(v == "" or VALUE.match(v) for v in values):
        hold.append("numbers_not_plain")
    if hold:
        return brief

    brief.update(
        status="ready",
        category=reading["category"],
        effect=reading["effect"],
        screen=snapshot["fields"]["screen"],
        version=snapshot["fields"]["version"],
        **texts,
        error_places=find_error_places(reading["error_text"], repo, tool["source_dirs"]),
        numbers=reading["numbers"],
        data_facts=snapshot["data_facts"],
    )
    return brief


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--tool", required=True)
    parser.add_argument("--snapshot", required=True)
    parser.add_argument("--reading", required=True)
    parser.add_argument("--repo", required=True)
    parser.add_argument("--out", required=True)
    args = parser.parse_args()
    brief = build_brief(read_json(args.snapshot), read_json(args.reading), load_tool(args.tool), args.repo)
    write_json(args.out, brief)
    print(f"status={brief['status']}")


if __name__ == "__main__":
    main()
