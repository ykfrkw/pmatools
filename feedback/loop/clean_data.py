"""Turn an attached CSV file into numbers with neutral labels.

The model steps never see a reporter's own words from a data file. Numbers stay,
known column names and risk-of-bias words stay, every other text becomes `label_1`, `label_2`, ... (the
same text gets the same label in every column, so study and arm structure
survives). Properties of the labels that cause real bugs, such as accents or
spaces at the end, are reported as facts instead.
"""

import csv
import io
import re

MAX_BYTES = 1_000_000
MAX_ROWS = 2000
MAX_COLUMNS = 40
NUMBER = re.compile(r"[+-]?(\d{1,15}(\.\d{0,15})?|\.\d{1,15})([eE][+-]?\d{1,3})?\Z")
COMMA_NUMBER = re.compile(r"[+-]?\d{1,15},\d{1,15}([eE][+-]?\d{1,3})?\Z")
ALMOST_NUMBER = re.compile(r"[<>=~]?\s*[-+\u2212]?\d+([.,]\d+)*\s*%?\Z")
MISSING = {"", "na", "nan", "null", ".", "-"}
RATING_WORDS = {"low", "high", "unclear", "moderate", "serious", "critical", "some concerns", "some", "l", "m", "h",
                "yes", "no", "y", "n", "true", "false"}


class UnreadableData(ValueError):
    """The message is one of this file's fixed words, never text from the file."""


def clean_csv(raw_bytes, known_columns):
    """`(csv_text, facts)`. Raises UnreadableData when the file is not a plain table."""
    if len(raw_bytes) > MAX_BYTES:
        raise UnreadableData("file_too_large")
    if b"\x00" in raw_bytes:
        raise UnreadableData("not_text")
    encoding = "utf-8"
    try:
        text = raw_bytes.decode("utf-8-sig")
    except UnicodeDecodeError:
        text, encoding = raw_bytes.decode("latin-1"), "not_utf8"

    first_line = text.split("\n", 1)[0]
    delimiter = max(",;\t", key=first_line.count)
    try:
        rows = [row for row in csv.reader(io.StringIO(text), delimiter=delimiter) if any(row)]
    except csv.Error:
        raise UnreadableData("not_a_table") from None
    if len(rows) < 2:
        raise UnreadableData("no_rows")
    header, body = rows[0], rows[1:]
    if len(header) > MAX_COLUMNS or len(body) > MAX_ROWS:
        raise UnreadableData("table_too_large")

    known = {name.lower(): name for name in known_columns}
    names, renamed = [], 0
    for position, name in enumerate(header, start=1):
        clean = known.get(name.strip().lower())
        if clean is None or clean in names:
            clean, renamed = f"column_{position}", renamed + 1
        names.append(clean)

    has_decimal_comma = delimiter != "," and any(COMMA_NUMBER.match(cell.strip()) for row in body for cell in row)
    labels = {}
    out = io.StringIO()
    writer = csv.writer(out, lineterminator="\n")
    writer.writerow(names)
    for row in body:
        cells = (row + [""] * len(header))[: len(header)]
        writer.writerow([_clean_cell(cell, labels, has_decimal_comma) for cell in cells])

    facts = {
        "rows": len(body),
        "columns": names,
        "columns_renamed": renamed,
        "uneven_rows": sum(len(row) != len(header) for row in body),
        "delimiter": {",": "comma", ";": "semicolon", "\t": "tab"}[delimiter],
        "encoding": encoding,
        "decimal_mark": "comma" if has_decimal_comma else "point",
        "labels_that_look_like_numbers": sum(bool(ALMOST_NUMBER.match(label.strip())) for label in labels),
        "distinct_labels": len(labels),
        "labels_with_non_ascii": sum(not label.isascii() for label in labels),
        "labels_with_outer_spaces": sum(label != label.strip() for label in labels),
        "labels_same_but_for_case": len(labels) - len({label.lower() for label in labels}),
        "longest_label": max((len(label) for label in labels), default=0),
    }
    return out.getvalue(), facts


def _clean_cell(cell, labels, has_decimal_comma):
    value = cell.strip()
    if value.lower() in MISSING:
        return ""
    if has_decimal_comma and COMMA_NUMBER.match(value):
        return value.replace(",", ".")
    if NUMBER.match(value) or value.lower() in RATING_WORDS:
        return value
    return labels.setdefault(cell, f"label_{len(labels) + 1}")
