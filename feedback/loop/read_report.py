"""Step 2a. One model call that turns a snapshot into the fixed form.

The model gets the report and nothing else: no tools, no files, no repository, no
follow-up turn. Its answer is untrusted until check_reading.py has passed it.
Credentials come from the job's short-lived identity (see README); this file never
handles a key.
"""

import argparse
import json
from pathlib import Path

from common import read_json, write_json

HERE = Path(__file__).resolve().parent
MODEL = "claude-opus-5-6"
MAX_TOKENS = 8000


def build_request(snapshot):
    report = {key: snapshot["fields"][key] for key in ("screen", "version", "happened", "expected", "steps")}
    report["data_facts"] = snapshot["data_facts"]
    # json.dumps escapes the text; "<" is escaped as well so that a report cannot
    # close the <report> element.
    encoded = json.dumps(report, ensure_ascii=False, indent=1).replace("<", "\\u003c")
    return {
        "model": MODEL,
        "max_tokens": MAX_TOKENS,
        "system": (HERE.parent / "prompts" / "read.md").read_text(encoding="utf-8"),
        "messages": [{"role": "user", "content": f"<report>\n{encoded}\n</report>"}],
        "output_config": {
            "effort": "low",
            "format": {"type": "json_schema", "schema": read_json(HERE / "reading_schema.json")},
        },
    }


def read_report(snapshot, client):
    """The filled-in form, or None when the model declined or did not finish it."""
    response = client.messages.create(**build_request(snapshot))
    if response.stop_reason != "end_turn":
        return None
    text = next((block.text for block in reversed(response.content) if block.type == "text"), "")
    try:
        return json.loads(text)
    except json.JSONDecodeError:
        return None


def main():
    import anthropic

    parser = argparse.ArgumentParser()
    parser.add_argument("--snapshot", required=True)
    parser.add_argument("--out", required=True)
    args = parser.parse_args()
    write_json(args.out, read_report(read_json(args.snapshot), anthropic.Anthropic()))


if __name__ == "__main__":
    main()
