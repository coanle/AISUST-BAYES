source("script/00_setup.R")

out_dir <- "results/robustness"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

load("data/imp_eurobarometro_def.RData")
sme <- make_sme(imp_list[[1]])

att <- function(fit) summ(extract(fit, "cate"))
no_odt <- setdiff(covs, "ODTUse")

set.seed(SEED); main <- match_ai(sme)
set.seed(SEED); wr   <- match_ai(sme, replace = TRUE)
set.seed(SEED); cal  <- match_ai(sme, link = "linear.logit", caliper = 0.2)
# set.seed() does not control the multi-threaded BART used for this propensity score
bps  <- match_ai(sme, distance = "bart", distance.options = list(seed = SEED))
set.seed(SEED); nodt <- match_ai(sme, covariates = no_odt)

designs <- list("Main: nearest 1:1, logit PS" = main,
                "Nearest 1:1 with replacement" = wr,
                "Caliper 0.2 SD of logit PS" = cal,
                "PS estimated by BART" = bps,
                "Without ODT" = nodt)
match_sizes <- data.frame(
  Specification = names(designs),
  matched_treated = sapply(designs, function(x) sum(to01(x$data$AIUse) == 1)),
  matched_controls = sapply(designs, function(x) sum(to01(x$data$AIUse) == 0)),
  row.names = NULL)

rob <- data.frame()

for (k in seq_along(outcomes)) {
  v <- outcomes[k]
  lab <- outcome_labels[[v]]
  s <- SEED + k
  add <- function(spec, est) data.frame(Specification = spec, Outcome = lab, t(est))

  rob <- rbind(rob,
    add("Main: nearest 1:1, logit PS", att(fit_bart(main$data, "AIUse", bart_covs, v, s))),
    add("Nearest 1:1 with replacement", att(fit_bart(wr$data, "AIUse", bart_covs, v, s))),
    add("Caliper 0.2 SD of logit PS", att(fit_bart(cal$data, "AIUse", bart_covs, v, s))),
    add("PS estimated by BART", att(fit_bart(bps$data, "AIUse", bart_covs, v, s))),
    add("Without ODT", att(fit_bart(nodt$data, "AIUse", c(no_odt, "country"), v, s))),
    add("No matching, BART (ATT)", att(fit_bart(sme, "AIUse", bart_covs, v, s))),
    add("BART propensity weighting (ATT)", summ(extract(fit_bart(sme, "AIUse", bart_covs, v, s, method.rsp = "p.weight"), "pate"))))
  cat(lab, "done:", format(Sys.time()), "\n")
}

loco <- data.frame()
for (cn in sort(unique(sme$country))) {
  d <- sme %>% filter(country != cn)
  set.seed(SEED)
  mm <- match_ai(d)
  for (k in seq_along(outcomes)) {
    v <- outcomes[k]
    loco <- rbind(loco, data.frame(Excluded = cn, Outcome = outcome_labels[[v]],
                                   t(att(fit_bart(mm$data, "AIUse", bart_covs, v, SEED + k)))))
  }
  cat("LOCO", cn, "done:", format(Sys.time()), "\n")
}

loco_summary <- loco %>%
  group_by(Outcome) %>%
  dplyr::summarise(min_est = min(est), max_est = max(est), min_lo = min(lo),
            all_exclude_zero = all(lo > 0),
            country_min = Excluded[which.min(est)], country_max = Excluded[which.max(est)])

write.csv(match_sizes,  file.path(out_dir, "matching_variants.csv"), row.names = FALSE)
write.csv(rob,          file.path(out_dir, "robustness.csv"), row.names = FALSE)
write.csv(loco,         file.path(out_dir, "loco.csv"), row.names = FALSE)
write.csv(loco_summary, file.path(out_dir, "loco_summary.csv"), row.names = FALSE)
