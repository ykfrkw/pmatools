# Installs what the DESCRIPTION files in /deps name. A missing `Imports` package stops the
# build; a missing `Suggests` package is only named, because the tests skip without it.
read_names <- function(fields) {
  text <- unlist(lapply(list.files("/deps", "[.]dcf$", full.names = TRUE),
                        function(file) read.dcf(file, fields = fields)))
  names <- trimws(sub("[(].*", "", unlist(strsplit(text[!is.na(text)], ","))))
  setdiff(unique(names), c("R", "", rownames(installed.packages(priority = "base"))))
}
needed <- union(read_names(c("Depends", "Imports")), c("testthat", "pkgload"))
wished <- setdiff(read_names("Suggests"), needed)
install.packages(c(needed, wished))
installed <- rownames(installed.packages())
message("Not installed, tests may skip: ", toString(setdiff(wished, installed)))
if (length(setdiff(needed, installed))) stop("Missing: ", toString(setdiff(needed, installed)))
