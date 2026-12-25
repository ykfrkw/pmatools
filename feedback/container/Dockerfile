# R with the packages that one tool and its tests need. Built from the maintainer's
# own DESCRIPTION files before any model runs; used afterwards without network.
FROM rocker/r2u:24.04@sha256:cba79a1ae43bc489581624a88d70944e33038b7997c6d58776fc41073c275360
COPY *.dcf /deps/
COPY install.R /deps/
RUN Rscript /deps/install.R
