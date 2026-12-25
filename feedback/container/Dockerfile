# R with the packages that one tool and its tests need. Built from the maintainer's
# own DESCRIPTION files before any model runs; used afterwards without network.
FROM rocker/r2u:24.04
COPY *.dcf /deps/
RUN Rscript -e ' \
  fields <- c("Depends", "Imports", "Suggests"); \
  text <- unlist(lapply(list.files("/deps", full.names = TRUE), \
    function(file) read.dcf(file, fields = fields))); \
  names <- unique(trimws(sub("[(].*", "", unlist(strsplit(na.omit(text), ","))))); \
  names <- setdiff(names, c("R", "", rownames(installed.packages(priority = "base")))); \
  install.packages(unique(c(names, "testthat", "pkgload")))'
