# Problem-report loop

Turns a problem report into a draft change, for pmatools, nmatools and later DRMA Tools.
**Nothing here is active.** The steps to switch it on are at the end.

## What it is for

| | |
|---|---|
| **Expected result** | A user who sees a wrong number or an error can say so in two minutes. A reproducible problem becomes a draft change with a test, and the maintainer only has to judge it. |
| **How we will know** | After 10 reports or three months, whichever comes first, count: reports received, reports held for a person, drafts opened, drafts merged as they were, and drafts closed. It works if at least half of the drafts are merged without rework and no attack got past step 2. |
| **What follows from it** | Every merged change leaves a test, so the same problem cannot come back unnoticed. Two or more reports about the same screen mean that the screen needs work, not one more repair. If most drafts are closed, take the fixing step out and keep the sorting. |

## How it works

```
report ─► 1 collect ─► 2 read, check ─► maintainer's tap ─► 3 fix ─► 4 verify ─► 5 draft ─► maintainer merges
            program      model, program                      model     program     program
```

| Step | Who | Sees | Can do | Cannot do |
|---|---|---|---|---|
| 1 `collect.py` | program | the issue | read issues | write anything |
| 2a `read_report.py` | model, no tools | the report as text | fill in a fixed form | read files, use the network, write to GitHub |
| 2b `check_reading.py` | program | the filled-in form | pass it on or hold it | |
| 3 `fix_report.py` | model, 9 tools | the checked form, neutral data, the repository | edit source files in a copy, write one test, run tests | see the report, use a shell or the network, write to GitHub |
| 4 `check_patch.py`, `verify_fix.py` | program | the change | run the tests without network | write to GitHub |
| 5 `draft_text.py` | program | the change | open a **draft** pull request | merge |

Two small jobs besides these set labels on the report and see nothing but its number.

The step that reads strangers' text has no way to act, and the steps that can write to
GitHub contain no model. The merge is always a person's.

### What stops an attack

The report can hold anything: orders to the AI, hidden text, a poisoned data file, a false
claim that a change was approved. We assume that a model can be talked into things, so
each barrier has to hold without the model's good will.

1. **Hidden text** (comments, collapsed parts, direction and blank characters) is removed, and its presence holds the report.
2. **Data files** lose their text. Numbers, known column names and risk-of-bias words stay; every other text becomes `label_1`, `label_2`, … Accents or spaces in labels are passed on as counts.
3. **The form** has fixed choices, numbers and three short texts. A program checks the texts for links, paths, commands, orders and unusual characters. Any hit holds the report for a person.
4. **Error messages** are not passed on. The program looks them up in the source and passes on the places that raise them.
5. **The fixing model** has nine small tools instead of a shell. It can read the repository without its hidden files, and change source files only, also through links.
6. **R code** runs in a container without network and without the job's identity.
7. **The change** may touch source files and one new test. Existing tests, workflows, `DESCRIPTION` and hidden files are out of reach. New calls such as `system()`, new addresses and new scripts are usually refused.
8. **The new test** has to fail without the change and pass with it.
9. **The draft** shows the texts in a plain block, where GitHub draws no links or headings.

Barriers 3 and 7 use lists of words. They catch the usual and the careless, not every
trick: a clever sentence or a hidden call can pass them. What holds then is that nothing
between the report and the merge has both the text and the means to act, and that a person
reads the change. **Read every changed line of a draft as if a stranger had written it.**

What no program here can see is a false claim about the *method* ("small studies should not
be counted"). The fixing model is told to check it, the reference values in the existing
tests hold against it, and the maintainer decides.

A report that is held, given up or stopped by an error is not lost. It gets the label
`loop - needs a person`, and the run's page says why: on the summary
when it was held or given up, in the log of the failed step otherwise.

## Data and privacy

Issues and attachments are public at once and stay readable after deletion. The form says
so before the first field, asks for made-up data and has a box to confirm it. The fixing
model is told to write its test with made-up data; the maintainer checks that it did. The
text of a report goes to the Claude API, and the form says that too. Reports about confidential data, or from people without a GitHub
account, need a second way in that is not public; that is not built.

## Costs

| | Per report | Note |
|---|---|---|
| GitHub Actions | 0 | Standard runners are free for public repositories. |
| Reading | about $0.05 | One call to Claude Opus 5.6: about 3,000 tokens in, 1,500 out. |
| Fixing | about $1 to $5 | Estimate, not measured: 20 to 40 turns with a cached context. |

These are API costs, separate from a Claude subscription. The Claude Console workspace of
the loop gets its own monthly limit. More than 10 reports in 24 hours stop the loop, and the
maintainer's tap stands before every repair.

## Adding a tool

A tool needs one file in `tools/` (screens, column names, folders, test commands), the
issue form with the same headings, and a copy of the workflow. Nothing in `loop/` changes.

For DRMA Tools, once its repository exists and is public: copy `tools/nmatools.json` to
`tools/drmatools.json`, set `tool` to the repository's name in lower case, and add `dose` to
`data_columns`. In a private repository the runners are not free and the form's required
fields are not enforced.

## Tests

```bash
pip install -r feedback/requirements.txt pytest
pytest feedback/tests
```

`tests/reports/` holds made-up reports, honest and hostile. The tests need git. They call no
model, no network, no Docker and no R.

Tried once by hand: a language model with the reading prompt sorted all 13 reports as
intended, and a seeded error in pmatools went through steps 3 to 5 with a scripted repair
and real R tests in a local container. **Not tried yet:** the workflow on GitHub, the image in
`container/`, both model calls through the API, and a repair written by a model.

## Switching on

Each step is the maintainer's. Do it for one repository first.

1. Merge the issue form and create the labels `problem-report`, `loop - waiting for go-ahead`, `loop - needs a person` and `loop - draft ready`. Without the first label the form works, and the loop does not start.
2. In the Claude Console, create a workspace for the loop with a monthly spend limit. Under *Workload identity*, connect GitHub Actions with two rules: `repo:ykfrkw/<repo>:environment:feedback-read` and `repo:ykfrkw/<repo>:environment:feedback-fix`. No API key is created.
3. In the repository, create the environments `feedback-read` and `feedback-fix`, both limited to the default branch. Make yourself the required reviewer of `feedback-fix`. The loop refuses to start without one. To let repairs start by themselves later, take the reviewer off and set the variable `FEEDBACK_FIX_WITHOUT_ASKING` to `on`.
4. Set the repository variables `ANTHROPIC_FEDERATION_RULE_ID` (in each environment, its own), `ANTHROPIC_ORGANIZATION_ID`, `ANTHROPIC_SERVICE_ACCOUNT_ID` and `ANTHROPIC_WORKSPACE_ID`. They are identifiers, not secrets.
5. Allow GitHub Actions to create pull requests (Settings, Actions, General).
6. Copy `workflow/feedback-loop.yml` to `.github/workflows/` and set `LOOP_REF` to a reviewed commit of this repository.
7. Build the image in `container/` once and run the unchanged tests in it. They have to pass, or every repair is refused. Start with pmatools: on Linux, nmatools has two rounding differences in `test-bcnma-equivalence.R`, and `test-plot-trim-margins.R` needs `pdftools`, which its `DESCRIPTION` does not name.
8. Set the repository variable `FEEDBACK_LOOP` to `on`. File one report yourself and follow it to the draft.

To switch off, delete the variable `FEEDBACK_LOOP`.

## Why not something simpler

- **`claude-code-action` on issues.** In 2026 a single issue was enough to make such a workflow leak its credentials and take over the repository, because the model that read the issue also had tools and a token ([Flatt Security](https://flatt.tech/research/posts/poisoning-claude-code-one-github-issue-to-break-the-supply-chain/)). It has been repaired since, but the pattern of one model that reads and acts is what this loop avoids.
- **A personal assistant that reads the issues.** It holds access to mail, files and other repositories, which is the wrong place for strangers' text.
- **Fixed fields only, no free text.** Safer, but reports then lack what is needed to find the cause.
