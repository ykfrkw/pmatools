# medRxiv pre-submission checklist — pmatools manuscript

Prepared 2026-12-17 for the author's final review. **Nothing has been uploaded,
submitted or sent.** Logging in to medRxiv, the author declarations, the licence
choice and the final Submit are for the author alone.

Rule sources (read 2026-12-17): medRxiv Submission Guide
(https://www.medrxiv.org/submit-a-manuscript) and FAQ
(https://www.medrxiv.org/about/faq).

Status keys: **OK** — checked against the files in this folder;
**AUTHOR** — only the author can decide or confirm (listed again at the end).

## 1. Files

| Item | Status | Note |
|---|---|---|
| Single PDF with text, tables and figures | OK | `manuscript.pdf` (built by `build.sh`; 21 pages, A4, line numbers, 1.6 line spacing). medRxiv does not require line numbers or double spacing; they are included for readers and screeners. |
| Title, authors, affiliations and abstract on the title page | OK | Page 1. |
| No transparent-background images | OK | All figures are opaque PNG. |
| Supplementary files | OK (none needed) | Data, code and outputs are in the public repository; Data availability statement points there. |
| Reproduction | OK | `Rscript paper/medrxiv/analysis/reproduce.R` regenerates Tables 2–3, Figures 3–4; `run_twice.sh` confirms byte-identical outputs; `capture_screens.R` regenerates Figures 1–2 from a locally running app. |

## 2. Scope (medRxiv FAQ: tool announcements alone are not accepted)

| Item | Status | Note |
|---|---|---|
| Complete research article (Introduction, Methods, Results, Discussion) | OK | Methods describe the algorithms; Results report data produced by applying the software (concordance, reproducibility, worked application, sensitivity analysis, a defect found). |
| Health-related | OK | Certainty of evidence for clinical questions; worked example in depression. |
| Category | AUTHOR | Suggested: *Epidemiology* or *Health Informatics*. medRxiv allows one category. |
| Not already posted elsewhere / accepted / published | **AUTHOR** | A 2026-05 draft titled "{pmatools}: an R package for pairwise meta-analysis with GRADE assessment" exists as a *Research Synthesis Methods* "Software Focus" proof (`manuscript/draft_Proof_hi.pdf` in the main checkout, untracked). Its status (not submitted / under review / rejected / accepted) decides whether medRxiv can post this, and whether RSM's preprint policy allows it. |

## 3. Statements medRxiv requires

| Statement | Status | Text in manuscript |
|---|---|---|
| Competing interests (incl. payments in past 36 months) | OK — author-confirmed 2026-12-16 | "The author declares no competing interests." |
| Funding | OK — author-confirmed 2026-12-16 | "This work received no external funding." |
| Ethics / IRB | OK (draft) — AUTHOR to confirm | "Only aggregate data from published trials … ethical approval was not required." medRxiv requires an IRB statement only for research with human participants, samples or identifiable data. |
| Clinical trial registration | OK (not applicable) | No trial; no registration needed. |
| Data availability | OK | Repository URL, commit, file path of the data and scripts. |
| AI use disclosure (FAQ: detail AI use; no AI authors) | OK (draft) — AUTHOR to confirm wording | Claude (Anthropic) assisted with code and with drafting/editing; author takes responsibility. |
| Author contributions | OK | CRediT, single author. |
| All co-authors approve | OK | Single author. |
| Licence | **AUTHOR** | Options: CC BY, CC BY-NC, CC BY-ND, CC BY-NC-ND, CC0, no reuse. The software itself is CC BY 4.0; CC BY is the consistent choice but it is the author's decision. |

## 4. Metadata for the submission form (copy-paste)

- **Title:** pmatools: development and verification of an open-source R package and web application that applies the Core GRADE series to pairwise meta-analysis
- **Author:** Yuki Furukawa — ORCID: **AUTHOR** (not in the repository)
- **Affiliations:** (1) Department of Psychiatry and Psychotherapy, TUM School of Medicine and Health, Technical University of Munich, Munich, Germany; (2) German Center for Mental Health (DZPG), partner site Munich-Augsburg, Germany; (3) Department of Neuropsychiatry, The University of Tokyo, Tokyo, Japan — **AUTHOR: confirm all three are current** (taken from the 2026-05 RSM draft)
- **Corresponding author e-mail:** **AUTHOR** — left as a placeholder in the PDF title page on purpose (no e-mail addresses are committed to GitHub). Insert before building the final PDF.
- **Abstract:** sections Background / Methods / Results / Conclusions of `manuscript.md` (286 words).
- **Keywords:** GRADE; certainty of evidence; meta-analysis; systematic review; R package; reproducibility; Summary of Findings

## 5. Consistency checks between manuscript, data and outputs

| Check | Status |
|---|---|
| Every number in Results and Tables 2–3 matches `analysis/output/*.csv` | OK |
| Participants per outcome (4,762 / 4,721 / 4,542) count only trials contributing to the estimate | OK (R functions). The Shiny app shows 4,808 for response — reported in the manuscript as a defect found. |
| All 27 journal references retrieved from PubMed / CrossRef (`tools/fetch_references.py` → `references.json`); 3 non-journal items in `references_manual.bib` | OK |
| Software version and commit stated (0.12.1, d98736c; app 3.14.0) | OK — **update if the app fix below changes the version** |
| No personal data, no e-mail addresses, no local paths in committed files | OK |

## 6. Before submitting — items only the author can settle (要確認)

**Submission is on hold at the author's request (2026-12-17). This package is
not "ready for submission".**

1. **Acknowledgements** — the author is still confirming them; the PDF carries
   only the placeholder "[要確認: 謝辞はオーナーが確認中]". Per the 2026-12-16
   handoff, permission replies are checked on 2026-12-30 and names without
   permission are dropped.
2. **RSM status of the 2026-05 draft** (accepted/published → medRxiv will not post; under review → check RSM preprint policy). Determines whether to submit at all.
3. **Fix the Shiny Summary of Findings participant count first?** The app counts the 46 participants of a trial that did not report the outcome (4,808 vs 4,762). The manuscript currently reports this as a defect "to be corrected in the next release". Recommended: fix and redeploy, then change that sentence to "has been corrected in version x.y" and rebuild.
4. **Licence choice** (recommended CC BY, matching the software).
5. **Corresponding e-mail, ORCID, and the three affiliations** — insert/confirm, then rebuild the PDF locally (do not commit the e-mail).

Also for the author's eye (not blocking): the medRxiv category; whether to keep line numbers; and that the ratings in the worked example are illustrative, not a re-rating of the 2024 review.
