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
| Not already posted elsewhere / accepted / published | OK — author-confirmed 2026-12-17 | The 2026-05 *Research Synthesis Methods* submission was rejected/withdrawn, so medRxiv may post this. The manuscript says nothing about review elsewhere. |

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
| Licence | OK — author-decided 2026-12-17 | CC BY. Stated on the title page and in the Declarations; select CC BY on the medRxiv form. |

## 4. Metadata for the submission form (copy-paste)

- **Title:** pmatools: development and verification of an open-source R package and web application that applies the Core GRADE series to pairwise meta-analysis
- **Author:** Yuki Furukawa — ORCID: 0000-0003-1317-0220 (ORCID public record; Europe PMC record of PMID 42232685) — **AUTHOR: confirm**
- **Affiliations:** (1) Department of Psychiatry and Psychotherapy, TUM School of Medicine and Health, Technical University of Munich, Munich, Germany; (2) German Center for Mental Health (DZPG), partner site Munich-Augsburg, Germany; (3) Department of Neuropsychiatry, The University of Tokyo, Tokyo, Japan — matches the affiliations in PMID 42232685 (EClinicalMedicine 2026), 41953819 and 41585458; **AUTHOR: confirm all three are current**
- **Corresponding author e-mail:** **AUTHOR** — left as a placeholder in the PDF title page on purpose (no e-mail addresses are committed to GitHub). Insert it only when building the final PDF locally from a file outside the repository (see `README.md`).
- **Abstract:** sections Background / Methods / Results / Conclusions of `manuscript.md` (295 words).
- **Keywords:** GRADE; certainty of evidence; meta-analysis; systematic review; R package; reproducibility; Summary of Findings

## 5. Consistency checks between manuscript, data and outputs

| Check | Status |
|---|---|
| Every number in Results and Tables 2–3 matches `analysis/output/*.csv` | OK |
| Participants per outcome (4,762 / 4,721 / 4,542) count only trials contributing to the estimate | OK. The package/app count of 4,808 for response was a defect, corrected in pmatools PR 44 and reported as such in the manuscript. |
| All 27 journal references retrieved from PubMed / CrossRef (`tools/fetch_references.py` → `references.json`); 3 non-journal items in `references_manual.bib` | OK |
| Software version and commit stated (0.12.1, d98736c; app 3.14.0) | OK — **update the commit after PR 44 is merged (the fix is not in d98736c); the analysis outputs are unchanged by the fix (SHA-256 manifest identical)** |
| No personal data, no e-mail addresses, no local paths in committed files | OK |

## 6. Before submitting — items only the author can settle (要確認)

Decisions of 2026-12-17: medRxiv allowed (RSM draft rejected/withdrawn); licence CC BY;
count bug fixed first (PR 44).

1. **Acknowledgements** — the author is still confirming them; the PDF carries
   only the placeholder "[要確認: 謝辞はオーナーが確認中]". Per the 2026-12-16
   handoff, permission replies are checked on 2026-12-30 and names without
   permission are dropped.
2. **Merge PR 44, then update the software commit** in the Declarations (and the
   test counts if they change: 949 tests, 4,769 package and 3,574 app expectations
   on the fix branch). The app on shinyapps.io is redeployed separately.
3. **Corresponding e-mail** — insert only in a local build (`README.md`); confirm the ORCID and the three affiliations.
4. The medRxiv form itself (category, declarations, licence = CC BY, Submit) is for the author alone.

Also for the author's eye (not blocking): the medRxiv category; whether to keep line numbers; and that the ratings in the worked example are illustrative, not a re-rating of the 2024 review.
