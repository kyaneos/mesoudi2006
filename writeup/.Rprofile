# The report renders from writeup/, so point renv at the repo one folder up
# and load its packages, the same ones renv.lock lists
Sys.setenv(RENV_PROJECT = normalizePath(".."))
source("../renv/activate.R")
# install any packages in renv.lock that aren't installed yet, so a first
# render works without running renv::restore() by hand
renv::restore(prompt = FALSE)
