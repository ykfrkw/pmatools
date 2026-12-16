# Quality checklist: medRxiv methods/software research article (v0.1.0)

Fixed 2026-12-17 before scoring. Sources: medRxiv Submission Guide and FAQ
(read 2026-12-17: scope of tool papers, required statements, AI disclosure);
quality-loop checklist format. Pass rule (quality-loop): every **required**
item "yes" and at least 80% of all items "yes".

| ID | Layer | Required | Question (yes = good) | Source |
|---|---|---|---|---|
| L0-1..5 | L0 | yes | Introduction, Methods, Results, Discussion and References headings exist | medRxiv FAQ (complete research article) |
| L0-6..10 | L0 | yes | Competing interests, Funding, Ethics, data availability and AI-use statements exist | medRxiv Submission Guide; FAQ (AI) |
| L0-11 | L0 | no | No paragraph longer than 1,600 characters | readability |
| J01 | Jev | no | The abstract reports concrete numerical results, not only a description of features | journal abstract norms |
| J02 | Jev | no | Methods give enough detail (versions, data, comparisons) to repeat the verification | reproducibility |
| J03 | Jev | yes | Results report data produced by applying the software, not only a list of features | medRxiv FAQ: tool announcements alone are out of scope |
| J04 | Jev | yes | Every numerical cut-off that is pmatools' own is identified as a convention, not as a Core GRADE criterion | scientific accuracy |
| J05 | Jev | yes | No unsupported superlatives or priority claims ("first", "only", "best") | scientific accuracy |
| J06 | Jev | no | Limitations state what the verification did not test | reporting norms |
| J07 | Jev | no | Free of promotional or AI-typical wording (pivotal, underscore, landscape, showcase, etc.) | humanizer-academic |
| J08 | Jev | no | Conclusions follow from the reported results and do not go beyond them | reporting norms |
| J09 | Jev | no | Each table and figure is cited in the text and has a caption that explains it without the text | reporting norms |
| J10 | Jev | no | Discrepancies or unfavourable findings are reported, not omitted | research integrity |
| J11 | Jev | no | The AI-use statement names the tool and what it was used for | medRxiv FAQ (AI) |
| J12 | Jev | no | Software and data availability give a URL and a version or commit | medRxiv Submission Guide |
| C01 | claude_only | yes | Every number in the abstract matches Results and Tables | consistency |
| C02 | claude_only | no | A methodologist would find the argument easy to follow, without needless repetition | readability |

```json
{
  "version": "0.1.0",
  "preamble": "An English-language preprint for medRxiv describing an R package and web application that operationalises the Core GRADE certainty-of-evidence series for pairwise meta-analysis, with a numerical verification and a worked application. Readers are systematic reviewers and methodologists.",
  "pass_threshold": 0.90,
  "fail_threshold": 0.10,
  "l0": [
    {"id": "L0-1", "type": "heading_match", "pattern": "^Introduction", "levels": [1]},
    {"id": "L0-2", "type": "heading_match", "pattern": "^Methods", "levels": [1]},
    {"id": "L0-3", "type": "heading_match", "pattern": "^Results", "levels": [1]},
    {"id": "L0-4", "type": "heading_match", "pattern": "^Discussion", "levels": [1]},
    {"id": "L0-5", "type": "heading_match", "pattern": "^References", "levels": [1]},
    {"id": "L0-6", "type": "text_match", "pattern": "Competing interests"},
    {"id": "L0-7", "type": "text_match", "pattern": "\\*\\*Funding"},
    {"id": "L0-8", "type": "text_match", "pattern": "\\*\\*Ethics"},
    {"id": "L0-9", "type": "text_match", "pattern": "data availability"},
    {"id": "L0-10", "type": "text_match", "pattern": "artificial intelligence"},
    {"id": "L0-11", "type": "max_paragraph_chars", "max": 1600}
  ],
  "jev": [
    {"id": "J01", "section": "Abstract", "task": "Does the abstract report concrete numerical results?", "true": "The abstract gives specific numbers from the verification or application (estimates, agreement, counts).", "false": "The abstract only describes features or aims without numerical results."},
    {"id": "J02", "section": "Methods", "task": "Do the Methods give enough detail to repeat the verification?", "true": "Software versions, data source, outcomes, model settings and the comparisons made are stated.", "false": "Key details needed to repeat the verification are missing."},
    {"id": "J03", "section": "Results", "task": "Do the Results report data produced by applying the software?", "true": "Results present measured outputs (numerical agreement, reproducibility, ratings, sensitivity analysis) obtained by running the software.", "false": "Results mainly list features or describe the interface without data."},
    {"id": "J04", "section": "Methods", "task": "Are the software's own numerical cut-offs distinguished from the cited guidance?", "true": "Each cut-off that is not in the cited Core GRADE sources is explicitly labelled as the software's convention.", "false": "Some cut-offs are presented as if they were Core GRADE criteria."},
    {"id": "J05", "task": "Is the text free of unsupported superlatives or priority claims?", "true": "There are no claims such as first, only, best or unique without supporting evidence.", "false": "The text contains unsupported superlatives or priority claims."},
    {"id": "J06", "section": "Discussion", "task": "Do the limitations state what the verification did not test?", "true": "The limitations say which questions (e.g. effect on reviewer agreement or accuracy) the verification did not address.", "false": "The limitations do not say what remains untested."},
    {"id": "J07", "task": "Is the text free of promotional or AI-typical wording?", "true": "Plain academic wording without words such as pivotal, underscore, landscape, showcase, delve, testament.", "false": "Promotional or AI-typical wording appears."},
    {"id": "J08", "section": "Discussion", "task": "Do the conclusions follow from the reported results?", "true": "Conclusions restate what was shown and do not claim benefits that were not tested.", "false": "Conclusions go beyond the results, for example claiming improved reviewer accuracy."},
    {"id": "J09", "task": "Are all tables and figures cited in the text and captioned informatively?", "true": "Each table and figure is referred to in the text and its caption explains what it shows.", "false": "A table or figure is not cited or its caption is uninformative."},
    {"id": "J10", "section": "Results", "task": "Are discrepancies or unfavourable findings reported?", "true": "Differences between implementations or defects found during verification are reported, or none occurred.", "false": "The text suggests discrepancies were found but does not report them."},
    {"id": "J11", "section": "Declarations", "task": "Does the AI-use statement name the tool and its uses?", "true": "The statement names the AI tool and says what it was used for and who is responsible.", "false": "The statement is missing or vague."},
    {"id": "J12", "section": "Declarations", "task": "Do the availability statements give a URL and a version or commit?", "true": "A repository URL and a version number or commit identifier are given.", "false": "The URL or the version is missing."}
  ],
  "claude_only": ["C01", "C02"]
}
```
