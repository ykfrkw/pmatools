"""Step 5. The title and the text of the draft pull request.

Everything here is fixed text except the sentences of the brief and the fixing step's
two short explanations. All of them pass the text check, and they stand in one text
block, where GitHub draws no links, pictures or headings and closes no issues.
"""

import argparse
import textwrap
from pathlib import Path

from common import find_unsafe_text, plain_typography, read_json

NOTE_LIMIT = 700


def explain(text):
    text = plain_typography((text or "").replace("`", "'"))
    if not text or find_unsafe_text(text, NOTE_LIMIT):
        return "(left out: the text did not pass the check; read the change itself)"
    return text


def build_title(brief):
    return f"Report #{int(brief['issue'])}: {brief['category'].replace('_', ' ')} ({brief['screen']}) [skip ci]"


def build_body(brief, note):
    lines = [
        ("Reported", brief["symptom"]),
        ("Settings", brief["settings"] or "not stated"),
        ("Expected by the reporter", brief["expected_behaviour"] or "not stated"),
        *((f"Number, {n['quantity']}", f"shown {n['shown'] or '?'}, expected {n['expected'] or '?'}")
          for n in brief["numbers"]),
        ("Cause, as the AI sees it", explain(note["cause"])),
        ("Change", explain(note["change"])),
    ]
    summary = "\n\n".join(textwrap.fill(f"{name}: {text}", 88) for name, text in lines)
    return f"""An AI wrote this change from report #{int(brief['issue'])}. Nobody has read it yet.

```text
{summary}
```

## Checked by programs

- The new test fails without this change and passes with it.
- The earlier tests pass, and none of them was changed. The log of the step "Test the change" says how many were skipped.
- Only source files and one new test were touched.

## For the reader

The checks above do not find every hidden call. Read each changed line.

- [ ] The reporter was right about the method, not only about the number.
- [ ] The new test uses made-up data, not the reporter's.
- [ ] Results of earlier users change: a line in `NEWS.md` says who is affected.
- [ ] `SPEC.md` still describes what the code does.
"""


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--brief", required=True)
    parser.add_argument("--note", required=True)
    parser.add_argument("--out", required=True)
    args = parser.parse_args()
    brief = read_json(args.brief)
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)
    (out / "title.txt").write_text(build_title(brief) + "\n", encoding="utf-8")
    (out / "body.md").write_text(build_body(brief, read_json(args.note)), encoding="utf-8")


if __name__ == "__main__":
    main()
