# EDU_COPY (R/educational_copy.R) is the app's copy deck. Two things are
# asserted here: the shape the UI reads it through, and the one-line cap on
# the strings that render as a `.pma-card-subtitle`.
#
# The five `how` bodies and their accessor `edu_domain_how()` are gone as of
# 0.5.1, together with `pma_how_collapse()` and `EDU_COPY$config_tab$intro`.
# All five domains draw their algorithm as a flowchart with the branch taken
# lit up (Indirectness since the living Core GRADE Guide's Fig 8-2), and the
# figure covers the ground the accordion used to. The assertions below are
# what stops the accordion coming back: it is one line to re-add, and each
# body was 100+ words that sat behind a click nobody made.

test_that("the collapsed 'How is this judged?' copy is gone", {
  expect_false(exists("edu_domain_how", mode = "function"))
  for (d in c("rob", "inconsistency", "indirectness", "imprecision", "pubias")) {
    expect_null(EDU_COPY$domains[[d]]$how, info = d)
  }
  # The Configuration tab's 115-word opener went the same way, and so did the
  # recitation of the three presentations Core GRADE 6 ranks. The DEPARTURE
  # from it stays: that one tells the reviewer their inferences must be weaker,
  # which is not a thing they can read off the screen.
  expect_null(EDU_COPY$config_tab$intro)
  expect_null(EDU_COPY$config_tab$continuous_intro)
  expect_true(nzchar(EDU_COPY$config_tab$continuous_departure))
})

test_that("every EDU_COPY subtitle fits one desktop line", {
  # The operational form of "delete first, shorten second, hide never". A muted
  # line under a control is read while the reviewer decides that control; past
  # EDU_COPY_SUBTITLE_WORD_CAP words it wraps to a second line and stops being
  # read at all, and a sentence that cannot be said in one line was not
  # answering the control it sat under.
  expect_gt(length(EDU_COPY_SUBTITLE_FIELDS), 0L)
  for (path in EDU_COPY_SUBTITLE_FIELDS) {
    text <- edu_copy_field(path)
    expect_true(is.character(text) && length(text) == 1L,
                info = paste(path, "- stale entry in EDU_COPY_SUBTITLE_FIELDS"))
    expect_lte(edu_copy_word_count(text), EDU_COPY_SUBTITLE_WORD_CAP)
  }
})

test_that("the saved-outcome copy no longer describes a Save button", {
  # There is none as of 0.5.1 (shiny/SPEC.md 3.4.14). `save_locked` was the
  # "saving is locked until..." note and was already dead code; the remaining
  # strings told the reviewer to press something. `save_intro` went with the
  # Step 3 section it introduced (shiny/SPEC.md 3.4.14).
  expect_null(EDU_COPY$multi_outcome$save_locked)
  expect_null(EDU_COPY$multi_outcome$save_intro)
  for (field in c("list_empty", "step4_intro", "step4_empty")) {
    text <- EDU_COPY$multi_outcome[[field]]
    expect_true(nzchar(text), info = field)
    expect_false(grepl("save it|Save a|press|button", text), info = field)
    # ... and each is now capped like every other subtitle.
    expect_true(paste0("multi_outcome$", field) %in% EDU_COPY_SUBTITLE_FIELDS,
                info = field)
  }
})

test_that("the clinical-question copy is complete for all four questions", {
  # The radio cannot render a question it has no label for, and the threshold
  # box cannot relabel itself for one it has no heading for. A value added to
  # PMA_CLINICAL_QUESTIONS without its copy would surface as an empty label
  # rather than as an error, so the vocabulary and the deck are checked against
  # each other rather than each on its own.
  copy <- EDU_COPY$config_tab
  for (field in c("question_labels", "question_headings")) {
    expect_setequal(names(copy[[field]]), PMA_CLINICAL_QUESTIONS)
    for (q in PMA_CLINICAL_QUESTIONS) {
      expect_true(nzchar(copy[[field]][[q]]), info = paste(field, q))
    }
  }
  for (field in c("question_section", "question_label", "question_intro")) {
    expect_true(nzchar(copy[[field]]), info = field)
  }
  # One scale phrase per summary measure the threshold box is offered for.
  expect_setequal(names(copy$question_threshold_units),
                  c("OR", "RR", "HR", "RoM", "SMD", "MD", "ARD"))
  expect_setequal(names(copy$question_threshold_units),
                  names(EDU_COPY$threshold_labels))

  # question_help covers the three questions whose body copy is its own string,
  # plus `margin_source`, the one instruction the two margin questions share.
  # `important_superiority` is deliberately absent: its help is whatever
  # threshold_help[[sm]] says, which is what keeps the default question
  # byte-identical to the pre-0.5.1 tab. step3_threshold_copy() resolves that.
  expect_setequal(names(EDU_COPY$question_help),
                  c("superiority", "equivalence", "non_inferiority",
                    "margin_source"))
  expect_true(nzchar(EDU_COPY$question_help$margin_source))
  expect_null(EDU_COPY$question_help$important_superiority)
})

test_that("the question copy registers exactly the one line that is a subtitle", {
  # `question_intro` is the muted line under the radio, so it is registered and
  # capped like every other subtitle. The rest of the question copy is not, and
  # each exemption has a different reason - which is why they are named rather
  # than derived (see the comment above EDU_COPY_SUBTITLE_FIELDS).
  expect_true("config_tab$question_intro" %in% EDU_COPY_SUBTITLE_FIELDS)
  expect_lte(edu_copy_word_count(EDU_COPY$config_tab$question_intro),
             EDU_COPY_SUBTITLE_WORD_CAP)

  # Widget labels and headings, like `threshold_labels`: not subtitles.
  for (path in c("config_tab$question_section", "config_tab$question_label",
                 "config_tab$question_labels",
                 "config_tab$question_headings",
                 "config_tab$question_threshold_units")) {
    expect_false(path %in% EDU_COPY_SUBTITLE_FIELDS, info = path)
  }

  # The per-question help is the exemption that needs arguing. It renders
  # through .config_note(), which does hang the subtitle class on it, and it is
  # over the cap on purpose: it DEFINES THE QUESTION the threshold answers -
  # which side is tested, whether an empty box is a complete answer, why no
  # value is offered - rather than annotating the control. Delete-first cannot
  # apply to a sentence the reviewer cannot answer the control without, and
  # shorten-second cannot apply to two strings that close by quoting
  # PMA_NO_MARGIN_PLACEHOLDER verbatim.
  for (q in names(EDU_COPY$question_help)) {
    expect_false(paste0("question_help$", q) %in% EDU_COPY_SUBTITLE_FIELDS,
                 info = q)
    expect_gt(edu_copy_word_count(EDU_COPY$question_help[[q]]), 0L)
  }
  # The registry has no stale entry pointing into the new block either - which
  # the generic loop above would already catch, but this says which block.
  for (path in EDU_COPY_SUBTITLE_FIELDS[
        grepl("question", EDU_COPY_SUBTITLE_FIELDS, fixed = TRUE)]) {
    text <- edu_copy_field(path)
    expect_true(is.character(text) && length(text) == 1L, info = path)
  }
})

test_that("no clinical-question copy in the deck says MID", {
  # The screen says Threshold; the internals keep .has_mid() and mid_zone
  # (shiny/SPEC.md 4.5.1). test-step3-threshold.R audits every string the four
  # helpers can EMIT; this audits the deck itself, so a copy edit made here
  # fails here rather than two files away.
  deck <- c(EDU_COPY$config_tab$question_section,
            EDU_COPY$config_tab$question_label,
            EDU_COPY$config_tab$question_intro,
            EDU_COPY$config_tab$question_labels,
            EDU_COPY$config_tab$question_headings,
            EDU_COPY$config_tab$question_threshold_units,
            unlist(EDU_COPY$question_help, use.names = FALSE))
  expect_identical(unname(deck[grepl("\\bmid\\b", deck, ignore.case = TRUE)]),
                   character(0))
})

test_that("edu_copy_word_count() counts what a reader sees", {
  expect_equal(edu_copy_word_count("one two three"), 3L)
  # Copy is assembled with paste0() across source lines, so a joined string can
  # carry runs of whitespace. They are not words.
  expect_equal(edu_copy_word_count("  one   two\nthree  "), 3L)
  expect_equal(edu_copy_word_count(""), 0L)
})

test_that("edu_copy_field() returns NULL for a path that no longer exists", {
  # So a stale registry entry is reported as one, by name, rather than
  # erroring out of the loop above with nothing to identify it.
  expect_null(edu_copy_field("domains$rob$how"))
  expect_null(edu_copy_field("no_such$path"))
})

test_that("a step header carries a title and nothing else", {
  # The `what` paragraph each step used to open with is gone: it was re-read
  # on every visit, pushed the first control below the fold, and said the same
  # thing four times over. pma_step_header() takes the title alone now, so a
  # resurrected `$what` would be silently dropped rather than rendered - hence
  # the assertion on the shape, not just on the header.
  for (step in c("step1", "step2", "step3", "step4")) {
    entry <- EDU_COPY$steps[[step]]
    expect_named(entry, "title", info = step)
    expect_true(nzchar(entry$title), info = step)
  }
  expect_identical(names(formals(pma_step_header)), "title")
})

test_that("the Step 1 intro banner carries the SR&MA caveat", {
  # Formerly EDU_COPY$steps$step1$why, and restated verbatim in the Step 4
  # "How to cite" card; then a blocking modal. It is the one claim in the app
  # about the work AROUND the analysis, now an inline, dismissible banner.
  expect_null(EDU_COPY$intro_modal)
  intro <- EDU_COPY$intro_banner
  expect_setequal(names(intro), c("title", "body", "dismiss", "tour"))
  for (field in c("title", "dismiss", "tour")) {
    expect_true(nzchar(intro[[field]]), info = field)
  }
  body <- as.character(intro$body)
  expect_match(body, "pre-registered protocol", fixed = TRUE)
  expect_match(body, "dual independent screening and data extraction",
               fixed = TRUE)
  expect_match(body, "completed BEFORE the analysis", fixed = TRUE)
})

test_that("every rated domain still carries its Core GRADE reference", {
  # The domain tabs lost their `how` bodies; the reference line under each is
  # now the ONLY pointer to the source paper, so it is load-bearing.
  for (d in c("rob", "inconsistency", "indirectness", "imprecision", "pubias")) {
    entry <- EDU_COPY$domains[[d]]
    expect_true(nzchar(entry$header), info = d)
    expect_true(nzchar(entry$ref), info = d)
    # The `$ref_text` / `$doi` pair it replaced, so a half-done revert is a
    # failure here rather than a reference line that renders two ways.
    expect_null(entry$ref_text, info = d)
    expect_null(entry$doi, info = d)
  }
})

test_that("every domain reference is in the app's one citation style", {
  # First author, "et al.", journal abbreviation, year - and nothing else. The
  # six Core GRADE papers are all Guyatt / BMJ / 2025, so they carry the series
  # number as a prefix; without it the five tabs would cite one string. The
  # regex is what stops a volume, a page range or a DOI creeping back in.
  house_style <- "^(Core GRADE \\d\\. )?[A-Z][a-z]+ [A-Z]{1,2}, et al\\. .+\\. \\d{4}$"
  for (d in c("rob", "inconsistency", "indirectness", "imprecision", "pubias")) {
    expect_match(EDU_COPY$domains[[d]]$ref, house_style, info = d)
  }
  # Risk of bias and publication bias are both Core GRADE 4, so they render
  # identically. That is the source paper, not a copy-paste slip.
  expect_identical(EDU_COPY$domains$rob$ref, EDU_COPY$domains$pubias$ref)
})

test_that("every domain names the Core GRADE paper it cites, as a number", {
  # The number is what .core_grade_doi_url() is keyed on. Recovering it from
  # the "Core GRADE n." prefix instead would make any rewording of the citation
  # a dead link, so the field has to exist and has to agree with the prefix.
  for (d in c("rob", "inconsistency", "indirectness", "imprecision", "pubias")) {
    entry <- EDU_COPY$domains[[d]]
    expect_true(is.numeric(entry$core_grade), info = d)
    expect_match(entry$ref, paste0("^Core GRADE ", entry$core_grade, "\\. "),
                 info = d)
    expect_false(is.null(.core_grade_doi_url(entry$core_grade)), info = d)
  }
})

test_that("a domain reference links to the paper's DOI in a new tab", {
  # The `doi` argument came back as `url` in 0.5.1, fed from one map rather
  # than from a per-domain field, so every Core GRADE tab renders alike.
  expect_true("url" %in% names(formals(pma_reference)))
  ref <- as.character(pma_domain_reference(EDU_COPY$domains$rob))
  expect_match(ref, "Core GRADE 4. Guyatt G, et al. BMJ. 2025", fixed = TRUE)
  expect_match(ref, "https://doi.org/10.1136/bmj-2024-083864", fixed = TRUE)
  expect_match(ref, "target=\"_blank\"", fixed = TRUE)
  # target="_blank" without this hands the opened page a live window.opener.
  expect_match(ref, "rel=\"noopener\"", fixed = TRUE)
  # Indirectness cites a different paper; the two must not collapse.
  indir <- as.character(pma_domain_reference(EDU_COPY$domains$indirectness))
  expect_match(indir, "https://doi.org/10.1136/bmj-2024-083865", fixed = TRUE)

  # No url, no link: the reference still renders, as plain text. That is the
  # path Step 2's non-Core-GRADE citations take.
  plain <- as.character(pma_reference("Efthimiou O. Evid Based Ment Health. 2018"))
  expect_false(grepl("<a ", plain, fixed = TRUE))

  # Deleted with the per-domain DOI fields; it had no call sites left.
  expect_null(EDU_COPY$pmid_url)
})

# The two version helpers must not converge: Step 4's "How to cite" entry is
# pasted into someone's manuscript, so "Version 0.5.1 (vendored)." must never
# reach it, while the Step 2 environment block and the app footer do want the
# marker. Both tests below drive the *stamp* path, so they only mean anything
# when pmatools is not installed -- which is the deployed app's situation, and
# the one the citation is written for.
skip_unless_vendored <- function() {
  installed <- tryCatch(utils::packageVersion("pmatools"),
                        error = function(e) NULL)
  skip_if(!is.null(installed),
          "pmatools is installed, so the vendored stamp path is unreachable")
}

# Plain options() rather than withr::with_options(): withr is not in the app's
# DESCRIPTION, and the app test suite is not a package that can declare it.
with_version_stamp <- function(stamp, code) {
  previous <- options(pmatools.version_stamp = stamp)
  on.exit(options(previous), add = TRUE)
  force(code)
}

test_that("the citable version carries no provenance marker", {
  skip_unless_vendored()
  with_version_stamp("9.9.9", {
    expect_identical(pma_pmatools_version(), "9.9.9 (vendored)")
    expect_identical(pma_pmatools_version_number(), "9.9.9")
  })
})

test_that("an unknown version yields NULL rather than a sentinel string", {
  # The caller drops the whole "Version X." clause on NULL. An incomplete
  # citation is honest; "Version (vendored; version unknown)." is not.
  skip_unless_vendored()
  with_version_stamp(NULL, {
    expect_identical(pma_pmatools_version(), "(vendored; version unknown)")
    expect_null(pma_pmatools_version_number())
  })
})
