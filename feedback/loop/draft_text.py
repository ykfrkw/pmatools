"""Step 5. The title and the text of the draft pull request.

Everything here is fixed text except the sorted fields of the brief and the fixing
step's two short explanations. Those pass the same text check as the brief, and are
left out when they fail it.
"""

import argparse
from pathlib import Path

from common import find_unsafe_text, read_json

NOTE_LIMIT = 700


def explain(text):
    if not text or find_unsafe_text(text, NOTE_LIMIT):
        return "_Left out: the text did not pass the check. Read the change itself._"
    return text


def build_title(brief):
    return f"Report #{int(brief['issue'])}: {brief['category'].replace('_', ' ')} ({brief['screen']}) [skip ci]"


def build_body(brief, note):
    numbers = "\n".join(f"- {n['quantity']}: shown {n['shown'] or '?'}, expected {n['expected'] or '?'}"
                        for n in brief["numbers"])
    return f"""An AI wrote this change from report #{int(brief['issue'])}. Nobody has read it yet.

**Reported:** {brief['symptom']}

**Expected by the reporter:** {brief['expected_behaviour'] or 'not stated'}
{numbers}

**Cause, as the AI sees it:** {explain(note['cause'])}

**Change:** {explain(note['change'])}

## Checked by programs

- The new test fails without this change and passes with it.
- All earlier tests pass, and none of them was changed.
- Only source files and one new test were touched.

## For the reader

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
