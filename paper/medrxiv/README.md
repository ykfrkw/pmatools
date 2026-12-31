# Preprint manuscript (target: MetaArXiv)

Draft preprint describing pmatools, its numerical verification and a worked
application. **Not submitted.** Ready for the author's final check. The target is
MetaArXiv (decided 2026-12-31); the remaining steps are in `SUBMISSION_CHECKLIST_METAARXIV.md` §3.
The folder keeps the name `medrxiv` so that existing links and commit references still work.

| Path | What it is |
|---|---|
| `manuscript.md` | The manuscript (pandoc Markdown; citations are `[@pmidNNN]` keys) |
| `manuscript.pdf` | Built PDF (A4, line numbers, figures and tables embedded) |
| `analysis/reproduce.R` | Regenerates Tables 2–3, Figures 3–4 and `analysis/output/` |
| `analysis/run_twice.sh` | Runs `reproduce.R` twice and compares SHA-256 manifests |
| `analysis/capture_screens.R` | Figures 1–2: screen captures of a locally running app via {chromote} |
| `tools/fetch_references.py` | Builds `references.json` from PubMed / CrossRef records |
| `references_manual.bib` | The three non-journal references |
| `tools/quality-checklist.md` | The yes/no checklist used for the pre-review quality loop |
| `SUBMISSION_CHECKLIST_METAARXIV.md` | **Current**: MetaArXiv (OSF) form fields and items only the author can settle |
| `SUBMISSION_CHECKLIST.md` | Earlier medRxiv checklist, superseded 2026-12-31 |

Rebuild, from the repository root:

```bash
Rscript paper/medrxiv/analysis/reproduce.R
python3 paper/medrxiv/tools/fetch_references.py
sh paper/medrxiv/build.sh
```

`build.sh` needs pandoc 3 and xelatex (TinyTeX is enough) and the fonts Times
New Roman and Hiragino Mincho ProN (macOS). The corresponding author's e-mail is
deliberately a placeholder in the committed files. For the submission PDF, put
the address in a file outside the repository and run
`CORRESPONDING_EMAIL_FILE=/path/to/email.txt OUTPUT_PDF=/path/to/out.pdf sh paper/medrxiv/build.sh`.
