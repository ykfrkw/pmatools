"""Step 1. Take one issue and write a snapshot. No model, read-only access.

Reads:  the issue as GitHub returned it (JSON), the tool settings.
Writes: snapshot.json (fields of the form, cut and stripped of hidden text) and,
        when a CSV file was attached, data.csv with neutral labels.
The later steps work from this snapshot only, so editing the issue afterwards
changes nothing.
"""

import argparse
import re
import urllib.request
from pathlib import Path
from urllib.parse import urlsplit

from clean_data import MAX_BYTES, UnreadableData, clean_csv
from common import clean_text, load_tool, read_json, write_json

FIELD_LIMIT = 4000
FIELDS = {
    "What kind of problem is it?": "kind",
    "Where did it happen?": "screen",
    "What happened?": "happened",
    "What did you expect?": "expected",
    "How can we see it ourselves?": "steps",
    "Data file that shows the problem": "data",
    "Version": "version",
}
ATTACHMENT = re.compile(r"https://github\.com/user-attachments/(?:files|assets)/[\w.%/-]{1,200}")
DOWNLOAD_HOSTS = ("github.com", "githubusercontent.com")


class _SameSiteRedirects(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        if not is_allowed_url(newurl):
            raise UnreadableData("redirected_elsewhere")
        return super().redirect_request(req, fp, code, msg, headers, newurl)


def is_allowed_url(url):
    parts = urlsplit(url)
    host = parts.hostname or ""
    return parts.scheme == "https" and any(
        host == site or host.endswith("." + site) for site in DOWNLOAD_HOSTS)


def download(url):
    opener = urllib.request.build_opener(_SameSiteRedirects)
    with opener.open(url, timeout=30) as answer:
        return answer.read(MAX_BYTES + 1)


def split_form(body):
    """Answers by field id. A heading the form does not have stays part of the answer."""
    answers, current = {}, None
    for line in body.replace("\r\n", "\n").split("\n"):
        heading = line[4:].strip() if line.startswith("### ") else None
        if heading in FIELDS and FIELDS[heading] not in answers:
            current = FIELDS[heading]
            answers[current] = []
        elif current is not None:
            answers[current].append(line)
    joined = {key: "\n".join(lines).strip() for key, lines in answers.items()}
    return {key: "" if value == "_No response_" else value for key, value in joined.items()}


def build_snapshot(issue, tool, fetch=download):
    """`(snapshot, csv_text_or_None)` for one issue."""
    hold = []
    if issue.get("pull_request"):
        raise ValueError("a pull request, not an issue")
    if issue["user"]["type"] != "User":
        hold.append("sender_is_not_a_person")

    answers = split_form(issue.get("body") or "")
    if not answers.get("happened"):
        hold.append("not_from_the_form")

    fields, any_hidden = {}, False
    for key in ("happened", "expected", "steps"):
        fields[key], was_hidden = clean_text(answers.get(key), FIELD_LIMIT)
        any_hidden = any_hidden or was_hidden
    if any_hidden:
        hold.append("hidden_text")
    fields["screen"] = answers["screen"] if answers.get("screen") in tool["screens"] else "Not sure"
    version = re.match(r"\d{1,3}(\.\d{1,4}){1,3}", answers.get("version", ""))
    fields["version"] = version.group(0) if version else ""

    csv_text, facts = None, None
    links = [link for key in ("data", "steps", "happened") for link in ATTACHMENT.findall(answers.get(key, ""))]
    tables = [link for link in links if link.lower().endswith((".csv", ".txt"))]
    if links and not tables:
        facts = {"unreadable": "attachment_is_not_a_csv_file"}
    elif tables:
        try:
            csv_text, facts = clean_csv(fetch(tables[0]), tool["data_columns"])
        except UnreadableData as error:
            facts = {"unreadable": str(error)}
        except (ValueError, OSError):  # library errors may quote the address or the file
            facts = {"unreadable": "download_failed"}
    return {
        "tool": tool["tool"],
        "issue": int(issue["number"]),
        "fields": fields,
        "data_facts": facts,
        "hold": hold,
    }, csv_text


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--tool", required=True)
    parser.add_argument("--issue-json", required=True)
    parser.add_argument("--out", required=True)
    args = parser.parse_args()
    snapshot, csv_text = build_snapshot(read_json(args.issue_json), load_tool(args.tool))
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)
    write_json(out / "snapshot.json", snapshot)
    if csv_text is not None:
        (out / "data.csv").write_text(csv_text, encoding="utf-8")


if __name__ == "__main__":
    main()
