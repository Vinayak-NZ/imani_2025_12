## ---- load-data

pkgs <- c("foreign",
          "MASS",
          "mice",
          "effsize",
          "dplyr",
          "ggplot2",
          "knitr")

lapply(pkgs, function(p) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
})
