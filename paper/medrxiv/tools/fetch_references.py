"""Fetch CSL-JSON records for every [@pmidNNN] citation in manuscript.md.

Purpose: build references.json from PubMed (NCBI Literature Citation
Exporter) and CrossRef so that every cited article is a record retrieved from
the registry, not typed by hand. Inputs: manuscript.md. Outputs:
references.json. Depends on the Python standard library and network access to
api.ncbi.nlm.nih.gov and api.crossref.org. Non-PubMed works are listed in
DOI_KEYS (CrossRef) or kept by hand in references_manual.bib.
"""
import json
import re
import time
import urllib.request
from pathlib import Path

HERE = Path(__file__).resolve().parent.parent
NCBI_URL = "https://api.ncbi.nlm.nih.gov/lit/ctxp/v1/pubmed/?format=csl&id={}"
CROSSREF_URL = "https://api.crossref.org/works/{}/transform/application/vnd.citationstyles.csl+json"
DOI_KEYS = {"viechtbauer2010": "10.18637/jss.v036.i03"}
PAUSE_SECONDS = 0.4
CSL_FIELDS = ("type", "title", "author", "container-title",
              "container-title-short", "volume", "issue", "page", "issued",
              "DOI", "PMID")


def to_csl(record):
    """Keep the CSL fields pandoc reads; CrossRef returns some as lists."""
    clean = {}
    for field in CSL_FIELDS:
        value = record.get(field)
        if isinstance(value, list) and field not in ("author",):
            value = value[0] if value else None
        if value:
            clean[field] = value
    return clean


def fetch_json(url):
    request = urllib.request.Request(url, headers={"User-Agent": "pmatools-manuscript-build"})
    with urllib.request.urlopen(request, timeout=30) as response:
        return json.loads(response.read().decode("utf-8"))


def main():
    text = (HERE / "manuscript.md").read_text(encoding="utf-8")
    pmids = sorted(set(re.findall(r"@pmid(\d+)", text)))
    records = []
    for pmid in pmids:
        record = fetch_json(NCBI_URL.format(pmid))
        record["id"] = f"pmid{pmid}"
        records.append(record)
        time.sleep(PAUSE_SECONDS)
    for key, doi in DOI_KEYS.items():
        record = to_csl(fetch_json(CROSSREF_URL.format(doi)))
        record["id"] = key
        record["title"] = re.sub(r"\s+", " ", re.sub(r"</?i>", "", record["title"])).strip()
        records.append(record)
    (HERE / "references.json").write_text(
        json.dumps(records, indent=1, ensure_ascii=False), encoding="utf-8")
    print(f"{len(records)} records written")


if __name__ == "__main__":
    main()
