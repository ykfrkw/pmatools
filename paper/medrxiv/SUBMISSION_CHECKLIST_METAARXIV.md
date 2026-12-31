# MetaArXiv pre-submission checklist — pmatools manuscript (latest)

**This is the current checklist.** The author chose MetaArXiv on 2026-12-31, in place of
medRxiv: on 2026-12-31 medRxiv declined another of the author's tool papers as "not a
clinical research article with new data", and its FAQ says that simple computational
analyses of public data are generally not sufficient. This article's verification uses
published aggregate data, so medRxiv was dropped. `SUBMISSION_CHECKLIST.md` is the earlier
medRxiv version, kept for the record.

**Nothing has been uploaded, submitted or sent.** The OSF account, the submission form,
the author assertions, the licence choice and the final Submit are for the author alone.

Rule sources (read 2026-12-31): OSF Help, "Upload a Preprint" and "Preprint moderation
policies". MetaArXiv is an OSF Preprints service and is pre-moderated: a submission
stays private until a moderator accepts it. MetaArXiv preprints are not indexed in PubMed.

## 1. File

| Item | Status | Note |
|---|---|---|
| Manuscript PDF | AUTHOR | Build locally with `build.sh` (xelatex needed). OSF takes the PDF itself; no LaTeX source is required. Put the author's public e-mail address in the file named by `CORRESPONDING_EMAIL_FILE`. |
| Old affiliations | OK | Only "Department of Neuropsychiatry, The University of Tokyo" remains in `manuscript.md` and `tex/titlepage.tex`. |
| Acknowledgements | OK — settled 2026-12-30 | Version without names (no reply to the 2026-12-16 request). |
| Not posted elsewhere | OK | Never submitted to medRxiv; the 2026 *Research Synthesis Methods* submission was rejected, and Cambridge's policy says a preprint is not prior publication. |

## 2. Form fields (copy-paste)

| Field on the OSF form | What to enter |
|---|---|
| Title | pmatools: development and verification of an open-source R package and web application that applies the Core GRADE series to pairwise meta-analysis |
| Abstract | Background / Methods / Results / Conclusions of `manuscript.md` |
| Contributors | Yuki Furukawa (only author) — ORCID 0000-0003-1317-0220, **AUTHOR: confirm** |
| Affiliated institution | The University of Tokyo, if offered (optional) |
| License | CC-By Attribution 4.0 International (as stated on the title page) |
| Subjects | **AUTHOR** picks from the MetaArXiv list; aim for the meta-research / research-methods and medicine or statistics entries nearest to GRADE and meta-analysis |
| Tags | GRADE; certainty of evidence; meta-analysis; systematic review; R package; reproducibility; Summary of Findings |
| Publication DOI / date / citation | Leave empty (not published) |
| Conflict of interest | No (matches "The author declares no competing interests") |
| Public data | Available — https://github.com/ykfrkw/pmatools (data in `inst/extdata/cbti_depression.csv`, scripts and outputs in `paper/medrxiv/analysis/`, commit 5916ded) |
| Public preregistration | Not applicable (software development and verification; no study protocol) |
| Supplements | None needed; data and code are in the repository |

## 3. Before Submit — items only the author can settle

1. Build the PDF locally and look it over once (title page: one affiliation, Tokyo address, public e-mail).
2. Confirm the ORCID.
3. Pick the subjects on the form.
4. Submit on OSF. Moderation follows; nothing is public until a moderator accepts it.
