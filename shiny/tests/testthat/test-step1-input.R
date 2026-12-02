# test-step1-input.R - Step 1's column mapping, live table check and drop zone.
#
# The guess and the check are pure (R/step1_input.R, R/step1_table_check.R),
# so the rules are pinned here directly. The UI half is asserted on the HTML
# step1_ui() and pma_mapping_table_ui() render: there is no browser driver,
# but the ids and attributes that wire the pieces together can be read.

library(testthat)

foreign_headers <- function() {
  data.frame(Author = c("A", "A", "B", "B"), Arm = c("x", "y", "x", "y"),
             Total = c(10, 12, 9, 8), Responders = c(3, 5, 2, 1),
             age_mean = c(40, 41, 39, 42), stringsAsFactors = FALSE)
}

test_that("headers the package knows are reported as detected, not guessed", {
  data <- data.frame(study = "A", treatment = "x", n_randomized = 1,
                     d_r = 1, rob_d = "low", stringsAsFactors = FALSE)
  guess <- pma_guess_column_mapping(data)
  by_role <- stats::setNames(guess$column, guess$role)
  expect_equal(unname(by_role[c("studlab", "treat", "n", "event", "rob")]),
               c("study", "treatment", "n_randomized", "d_r", "rob_d"))
  expect_true(all(guess$status[guess$role %in% c("studlab", "treat", "n")] ==
                    "detected"))
  expect_false(pma_mapping_needs_review(guess))
})

test_that("unfamiliar headers are guessed, and the guess asks for review", {
  guess <- pma_guess_column_mapping(foreign_headers())
  by_role <- stats::setNames(guess$column, guess$role)
  expect_equal(unname(by_role[c("studlab", "treat", "n", "event")]),
               c("Author", "Arm", "Total", "Responders"))
  expect_equal(guess$status[guess$role == "studlab"], "guessed")
  expect_true(pma_mapping_needs_review(guess))
})

test_that("a recognised measure stops the other outcome type being guessed", {
  data <- data.frame(study = c("A", "A"), arm = c("x", "y"), n = 1:2,
                     events = 1:2, age_mean = 1:2, age_sd = 1:2)
  guess <- pma_guess_column_mapping(data)
  expect_true(is.na(guess$column[guess$role == "mean"]))
  expect_true(is.na(guess$column[guess$role == "sd"]))
})

test_that("count columns are only guessed when their cells are numbers", {
  data <- data.frame(Author = "A", Arm = "x", Total = "many",
                     stringsAsFactors = FALSE)
  guess <- pma_guess_column_mapping(data)
  expect_true(is.na(guess$column[guess$role == "n"]))
  expect_equal(guess$status[guess$role == "n"], "missing")
})

guessed_column <- function(data, role) {
  guess <- pma_guess_column_mapping(data)
  guess$column[guess$role == role]
}

test_that("an identifier is not taken for a count, wherever it sits", {
  data <- data.frame(Author = c("A", "A"), Arm = c("x", "y"),
                     sample_id = 1:2, randomized = c(50, 48))
  expect_equal(guessed_column(data, "n"), "randomized")
})

test_that("publication bias is not risk of bias; a real RoB column is", {
  data <- data.frame(Author = "A", publication_bias = "low")
  expect_true(is.na(guessed_column(data, "rob")))
  data$`Risk of bias overall` <- "low"
  expect_equal(guessed_column(data, "rob"), "Risk of bias overall")
})

test_that("a subgroup column is not guessed as the arm", {
  data <- data.frame(Author = "A", subgroup = "adults", Allocation = "x")
  expect_equal(guessed_column(data, "treat"), "Allocation")
  expect_true(is.na(guessed_column(data.frame(Author = "A", subgroup = "a"),
                                   "treat")))
})

test_that("a standard error is not loaded as the SD", {
  data <- data.frame(Author = "A", Arm = "x", Total = 10, Mean_score = 4,
                     std_err = 1.2)
  expect_true(is.na(guessed_column(data, "sd")))
  data$Std_Dev <- 2.1
  expect_equal(guessed_column(data, "sd"), "Std_Dev")
})

test_that("a study year is not the study label", {
  data <- data.frame(study_year = 2020, Author = "A")
  expect_equal(guessed_column(data, "studlab"), "Author")
  expect_true(is.na(guessed_column(data.frame(studyYear = 2020), "studlab")))
})

test_that("two equally good candidates leave the role for the reviewer", {
  data <- data.frame(Author = "A", Arm = "x", Total = 10,
                     responders_itt = 3, responders_pp = 2)
  guess <- pma_guess_column_mapping(data)
  expect_true(is.na(guess$column[guess$role == "event"]))
  expect_equal(guess$status[guess$role == "event"], "ambiguous")
  # A whole-header match outranks a token match: no tie.
  data$responders <- 4
  expect_equal(guessed_column(data, "event"), "responders")
  html <- as.character(pma_mapping_table_ui(
    guess, names(data)[1:5],
    stats::setNames(ifelse(is.na(guess$column), "", guess$column), guess$role),
    character(0)))
  expect_match(html, "Several columns fit - please choose", fixed = TRUE)
})

test_that("applying the mapping renames onto roles without duplicating a name", {
  data <- data.frame(n = 1, Total = 2, Author = "A")
  mapped <- pma_apply_column_mapping(data, c(studlab = "Author", n = "Total"))
  expect_equal(names(mapped), c("n_unmapped", "n", "studlab"))
  expect_equal(mapped$n, 2)
  expect_identical(pma_apply_column_mapping(data, NULL), data)
})

test_that("one column mapped to two fields is reported against both", {
  problems <- pma_mapping_problems(c(studlab = "Author", treat = "Author",
                                     n = "Total", event = ""))
  expect_setequal(names(problems), c("studlab", "treat"))
  expect_match(problems[["treat"]], "Author", fixed = TRUE)
  expect_length(pma_mapping_problems(c(studlab = "A", treat = "B")), 0)
})

test_that("a clean table has no findings", {
  mapped <- pma_apply_column_mapping(
    foreign_headers(),
    c(studlab = "Author", treat = "Arm", n = "Total", event = "Responders"))
  findings <- pma_check_study_table(mapped)
  expect_equal(nrow(findings), 0)
  expect_match(pma_check_summary(findings), "No problems")
})

test_that("the check names each bad cell by its spreadsheet address", {
  data <- data.frame(studlab = c("A", "A", "B", "B", "C", "C"),
                     treat = c("x", "y", "x", "y", "x", "x"),
                     n = c("10", "ten", "9", "8", "5", "5"),
                     event = c("3", "2", "12", "-1", "1", "1"),
                     stringsAsFactors = FALSE)
  findings <- pma_check_study_table(data)
  cells <- findings$cell[nzchar(findings$cell)]
  expect_true("C3" %in% cells)                       # "ten": not a number
  expect_true("D4" %in% cells)                       # events 12 > n 9
  expect_true("D5" %in% cells)                       # negative events
  expect_match(findings$message[findings$cell == "C3"], "\"ten\"", fixed = TRUE)
  expect_match(findings$message[findings$cell == "D4"], "exceed", fixed = TRUE)
  # Duplicate study x arm rows are combined by ingest_data(), so they warn.
  dup <- findings[grepl("appears on 2 rows", findings$message), ]
  expect_equal(dup$severity, "warning")
  expect_equal(dup$rows, "6, 7")
  # ...and C then has one arm, which ingest_data() would refuse.
  expect_true(any(grepl("C has 1 arm", findings$message, fixed = TRUE) &
                    findings$severity == "error"))
  # Errors come first.
  expect_false(is.unsorted(findings$severity != "error"))
})

test_that("missing required columns and a missing measure are reported", {
  findings <- pma_check_study_table(data.frame(Author = "A", n = 1))
  expect_setequal(findings$column[findings$severity == "error"],
                  c("studlab", "treat"))
  expect_true(any(findings$severity == "warning" & findings$column == "event"))
  expect_match(pma_check_summary(findings), "2 problems to fix and 1 warning")
})

test_that("blank outcome cells are allowed: unreported studies stay in", {
  data <- data.frame(studlab = c("A", "A"), treat = c("x", "y"), n = c(5, 6),
                     event = c(NA, NA))
  expect_equal(nrow(pma_check_study_table(data)), 0)
})

test_that("pasted text keeps apostrophes and hashes in study labels", {
  parsed <- pma_parse_pasted_table(
    "study\tarm\tn\nO'Brien #1\tx\t5\nO'Brien #1\ty\t6")
  expect_equal(parsed$study, c("O'Brien #1", "O'Brien #1"))
  expect_equal(parsed$n, c(5L, 6L))
  comma <- pma_parse_pasted_table("study,arm,n\nA,x,1\nA,y,2")
  expect_equal(names(comma), c("study", "arm", "n"))
})

test_that("a single-quoted cell with a comma gets advice, not row.names jargon", {
  text <- "study,arm,n\n'Smith, 2020',x,5\n'Smith, 2020',y,6"
  err <- tryCatch(pma_parse_pasted_table(text), error = conditionMessage)
  expect_match(err, "Use double quotes around cells that contain commas or tabs",
               fixed = TRUE)
  expect_no_match(err, "row.names", fixed = TRUE)
  ok <- pma_parse_pasted_table('study,arm,n\n"Smith, 2020",x,5\n"Smith, 2020",y,6')
  expect_equal(ok$study, c("Smith, 2020", "Smith, 2020"))
})

test_that("the check stays fast on a 10,000-row table with two bad columns", {
  rows <- 10000L
  data <- data.frame(studlab = rep(sprintf("S%04d", seq_len(rows / 2)), each = 2),
                     treat = rep(c("x", "y"), rows / 2),
                     n = rep("ten", rows), event = rep(-1, rows),
                     stringsAsFactors = FALSE)
  elapsed <- system.time(findings <- pma_check_study_table(data))[["elapsed"]]
  expect_lt(elapsed, 0.5)
  expect_equal(nrow(findings), 2L * rows)
  html <- as.character(pma_table_check_ui(data, data))
  expect_equal(lengths(regmatches(html, gregexpr("<li", html))),
               PMA_CHECK_MAX_LISTED + 1L)
  expect_match(html, sprintf("+%d more not listed", 2L * rows - PMA_CHECK_MAX_LISTED),
               fixed = TRUE)
  expect_match(html, "20000 problems to fix", fixed = TRUE)
})

test_that("cell references and byte sizes read the way a person writes them", {
  expect_equal(pma_cell_ref(3, 2), "C3")
  expect_equal(pma_cell_ref(28, 1), "AB2")
  expect_equal(pma_format_bytes(512), "512 bytes")
  expect_equal(pma_format_bytes(2048), "2.0 KB")
  expect_equal(pma_format_bytes(3.5 * 1024^2), "3.5 MB")
})

test_that("Step 1 wraps the file input in a drop zone and ties paste to its check", {
  html <- as.character(step1_ui())
  expect_match(html, 'class="pma-dropzone"', fixed = TRUE)
  expect_match(html, 'id="data_file"', fixed = TRUE)
  expect_match(html, ".csv, .tsv, .xlsx", fixed = TRUE)
  expect_match(html, 'id="column_mapping_ui"', fixed = TRUE)
  expect_match(html, 'id="data_check_ui"', fixed = TRUE)
  expect_match(html, 'aria-describedby="data_paste_hint data_check_summary"',
               fixed = TRUE)
})

test_that("the mapping table opens when a required field was not recognised", {
  data <- foreign_headers()
  guess <- pma_guess_column_mapping(data)
  selected <- stats::setNames(ifelse(is.na(guess$column), "", guess$column),
                              guess$role)
  html <- as.character(pma_mapping_table_ui(guess, names(data), selected,
                                            character(0)))
  expect_match(html, "<details[^>]*open", perl = TRUE)
  expect_match(html, '<label for="map_studlab">Study (required)</label>',
               fixed = TRUE)
  expect_match(html, '<option value="Author" selected>', fixed = TRUE)
  expect_match(html, 'aria-describedby="map_studlab_status"', fixed = TRUE)
})

test_that("the mapping table is collapsed when everything was recognised", {
  data <- data.frame(studlab = "A", treat = "x", n = 1, event = 1)
  guess <- pma_guess_column_mapping(data)
  selected <- stats::setNames(ifelse(is.na(guess$column), "", guess$column),
                              guess$role)
  html <- as.character(pma_mapping_table_ui(guess, names(data), selected,
                                            character(0)))
  expect_no_match(html, "<details[^>]*open", perl = TRUE)
  expect_match(html, "all required columns recognised", fixed = TRUE)
})

test_that("a mapping problem is tied to its select and marks it invalid", {
  data <- foreign_headers()
  guess <- pma_guess_column_mapping(data)
  selected <- stats::setNames(ifelse(is.na(guess$column), "", guess$column),
                              guess$role)
  html <- as.character(pma_mapping_table_ui(
    guess, names(data), selected, c(treat = "Column clash")))
  expect_match(html, 'aria-describedby="map_treat_status map_treat_problem"',
               fixed = TRUE)
  expect_match(html, 'id="map_treat_problem"', fixed = TRUE)
  expect_match(html, 'aria-invalid="true"', fixed = TRUE)
})

test_that("the live check marks offending preview cells for screen readers too", {
  data <- data.frame(studlab = c("A", "A"), treat = c("x", "y"),
                     n = c("10", "ten"), event = c(1, 2),
                     stringsAsFactors = FALSE)
  html <- as.character(pma_table_check_ui(data, data))
  expect_match(html, 'class="pma-cell-error"', fixed = TRUE)
  expect_match(html, "(C3: Sample size is", fixed = TRUE)
  expect_match(html, 'id="data_check_summary"', fixed = TRUE)
  expect_match(html, "1 problem to fix", fixed = TRUE)

  error_html <- as.character(pma_table_check_ui(list(error = "Bad paste"), NULL))
  expect_match(error_html, "Bad paste", fixed = TRUE)
})
