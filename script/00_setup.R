library(dplyr)
library(tidyr)
library(MatchIt)
library(bartCause)

SEED <- 2026

outcomes <- c("Recycl", "RedNatRes", "SusEner", "DevSus")
outcome_labels <- c(Recycl    = "Recycling or reuse of materials",
                    RedNatRes = "Reducing consumption of natural resources",
                    SusEner   = "Saving energy or switching to sustainable energy sources",
                    DevSus    = "Developing sustainable products or services")

size_order <- c("Micro", "Small", "Medium")
region_order <- c("Northern Europe", "Western Europe", "Central Europe", "Southern Europe",
                  "Baltic States", "Central Eastern Europe", "Eastern Europe")
un_order <- c("Northern Europe (UN)", "Western Europe (UN)", "Southern Europe (UN)", "Eastern Europe (UN)")

covs <- c("ActYr", "Dim", "Turn", "region", "sector_final", "ODTUse")
bart_covs <- c(covs, "country")

to01 <- function(x) as.integer(as.character(x) == "1")

summ <- function(v) c(est = mean(v), lo = unname(quantile(v, .025)), hi = unname(quantile(v, .975)))

make_sme <- function(d) {
  d %>%
    filter((Dim < 10 & Turn <= 2e6) |
             (Dim >= 10 & Dim <= 49 & Turn <= 1e7) |
             (Dim >= 50 & Dim <= 249 & Turn <= 5e7)) %>%
    dplyr::mutate(
      DimGroup = case_when(Dim < 10 & Turn <= 2e6 ~ "Micro",
                           Dim >= 10 & Dim <= 49 & Turn <= 1e7 ~ "Small",
                           Dim >= 50 & Dim <= 249 & Turn <= 5e7 ~ "Medium"),
      ActYr = 2019 - RegYr,
      country = as.character(country),
      region = case_when(
        country %in% c("Germany", "Austria") ~ "Central Europe",
        country %in% c("Belgium", "The Netherlands", "Luxembourg", "France", "Ireland") ~ "Western Europe",
        country %in% c("Italy", "Spain", "Greece", "Portugal", "Malta", "Cyprus (Republic)") ~ "Southern Europe",
        country %in% c("Denmark", "Sweden", "Finland") ~ "Northern Europe",
        country %in% c("Poland", "Czech Republic", "Slovakia", "Hungary") ~ "Central Eastern Europe",
        country %in% c("Bulgaria", "Romania", "Croatia", "Slovenia") ~ "Eastern Europe",
        country %in% c("Estonia", "Latvia", "Lithuania") ~ "Baltic States"),
      region_un = case_when(
        country %in% c("Denmark", "Sweden", "Finland", "Estonia", "Latvia", "Lithuania", "Ireland") ~ "Northern Europe (UN)",
        country %in% c("Austria", "Belgium", "France", "Germany", "Luxembourg", "The Netherlands") ~ "Western Europe (UN)",
        country %in% c("Italy", "Spain", "Portugal", "Greece", "Malta", "Cyprus (Republic)", "Croatia", "Slovenia") ~ "Southern Europe (UN)",
        country %in% c("Bulgaria", "Czech Republic", "Hungary", "Poland", "Romania", "Slovakia") ~ "Eastern Europe (UN)"),
      Turn = log(Turn + 1)
    ) %>%
    filter(ActYr > 0)
}

match_ai <- function(d, covariates = covs, ...) {
  d$AIUse <- to01(d$AIUse)
  f <- reformulate(covariates, "AIUse")
  m <- matchit(f, data = d, method = "nearest", ratio = 1, ...)
  list(m = m, data = match.data(m))
}

fit_bart <- function(d, treat, covariates, y, seed, estimand = "att", ...) {
  X <- d[, covariates, drop = FALSE]
  if ("distance" %in% names(d)) X$ps <- d$distance
  bartc(response = to01(d[[y]]), treatment = to01(d[[treat]]), confounders = X,
        estimand = estimand, seed = seed, verbose = FALSE, ...)
}

icate <- function(fit) extract(fit, "icate")
