source("script/00_setup.R")
library(cobalt)
library(coda)
library(ggplot2)
library(scales)
library(sf)
library(rnaturalearth)

out_dir <- "results"
dir.create(out_dir, showWarnings = FALSE)

load("data/imp_eurobarometro_def.RData")

M <- length(imp_list)

odt_covs <- c("ActYr", "Dim", "Turn", "region", "sector_final", "AIUse")

cap_vars <- c(DigitStrategy   = "Strategy or action plan to digitalise",
              OrgInnov        = "New organisation of management or business model",
              DigiSkills      = "Lack of skills as a barrier to digitalisation",
              RightSkillStaff = "Good availability of skilled staff in the area",
              Infra           = "Good business infrastructure in the area")

cap_high <- function(d, v) {
  if (v %in% c("RightSkillStaff", "Infra")) as.character(d[[v]]) %in% c("3", "4") else to01(d[[v]]) == 1
}

group_draws <- function(d, tr) {
  out <- data.frame(ATT = rowMeans(d))
  for (g in size_order) out[[paste0("size:", g)]] <- rowMeans(d[, tr$DimGroup == g, drop = FALSE])
  for (g in region_order) out[[paste0("region:", g)]] <- rowMeans(d[, tr$region == g, drop = FALSE])
  for (g in un_order) out[[paste0("un:", g)]] <- rowMeans(d[, tr$region_un == g, drop = FALSE])
  for (g in sort(unique(tr$country))) out[[paste0("country:", g)]] <- rowMeans(d[, tr$country == g, drop = FALSE])
  out
}

cap_draws <- function(d, tr) {
  out <- data.frame(ATT = rowMeans(d))
  for (v in names(cap_vars)) {
    h <- cap_high(tr, v)
    out[[paste0("cap:", v, ":Yes")]] <- rowMeans(d[, h, drop = FALSE])
    out[[paste0("cap:", v, ":No")]] <- rowMeans(d[, !h, drop = FALSE])
  }
  out
}

summ_tab <- function(D, prefix) {
  cols <- grep(paste0("^", prefix), names(D), value = TRUE)
  data.frame(group = sub(prefix, "", cols, fixed = TRUE),
             t(sapply(cols, function(cc) summ(na.omit(D[[cc]])))),
             P_pos = sapply(cols, function(cc) mean(D[[cc]] > 0, na.rm = TRUE)),
             row.names = NULL)
}

evalue <- function(rr) ifelse(rr <= 1, 1, rr + sqrt(rr * (rr - 1)))

draws_ai  <- setNames(rep(list(list()), length(outcomes)), outcomes)
draws_odt <- setNames(rep(list(list()), length(outcomes)), outcomes)
draws_cap <- setNames(rep(list(list()), length(outcomes)), outcomes)
y0_ai    <- setNames(rep(list(list()), length(outcomes)), outcomes)
match_tab <- data.frame()
diag_tab  <- data.frame()
ppc_tab   <- data.frame()

for (i in seq_len(M)) {
  sme <- make_sme(imp_list[[i]])
  set.seed(SEED + i)
  mm <- match_ai(sme)
  dm <- mm$data
  tr <- dm[to01(dm$AIUse) == 1, ]
  nn <- summary(mm$m)$nn
  match_tab <- rbind(match_tab, data.frame(
    imputation = i, n_sample = nrow(sme),
    treated = sum(to01(sme$AIUse)), controls = sum(to01(sme$AIUse) == 0),
    matched_treated = nn["Matched", "Treated"], matched_controls = nn["Matched", "Control"],
    unmatched_controls = nn["Unmatched", "Control"], discarded = sum(nn["Discarded", ])))
  if (i == 1) {
    sme1 <- sme
    m1 <- mm$m
    dm1 <- dm
  }

  set.seed(SEED + i)
  m_odt <- matchit(reformulate(odt_covs, "ODTUse"), data = sme, method = "nearest", ratio = 1, replace = TRUE)
  dmo <- match.data(m_odt)

  for (k in seq_along(outcomes)) {
    v <- outcomes[k]
    s <- SEED + 100 * i + k
    fit <- fit_bart(dm, "AIUse", bart_covs, v, s)
    draws_ai[[v]][[i]] <- group_draws(icate(fit), tr)
    y0_ai[[v]][[i]] <- rowMeans(extract(fit, "mu.0"))
    fit_c <- fit_bart(dm, "AIUse", c(bart_covs, names(cap_vars)), v, s + 70)
    draws_cap[[v]][[i]] <- cap_draws(icate(fit_c), tr)

    if (i == 1) {
      ch <- extract(fit, "cate", combineChains = FALSE)
      chains <- mcmc.list(lapply(seq_len(nrow(ch)), function(r) mcmc(ch[r, ])))
      diag_tab <- rbind(diag_tab, data.frame(
        Outcome = outcome_labels[[v]],
        Rhat = gelman.diag(chains)$psrf[1, 1],
        ESS = unname(effectiveSize(chains)),
        draws = length(ch)))

      z <- to01(dm$AIUse)
      yobs <- to01(dm[[v]])
      mu <- extract(fit, "mu.obs", sample = "all")
      idx <- sample(nrow(mu), min(1000, nrow(mu)))
      yrep <- matrix(rbinom(length(idx) * ncol(mu), 1, mu[idx, ]), nrow = length(idx))
      for (g in c(1, 0)) {
        rep_p <- rowMeans(yrep[, z == g])
        ppc_tab <- rbind(ppc_tab, data.frame(
          Outcome = outcome_labels[[v]], group = ifelse(g == 1, "AI adopters", "Matched non-adopters"),
          observed = mean(yobs[z == g]), t(summ(rep_p)),
          ppp = mean(rep_p >= mean(yobs[z == g]))))
      }
    }

    fit_o <- fit_bart(dmo, "ODTUse", c(odt_covs, "country"), v, s + 50)
    draws_odt[[v]][[i]] <- data.frame(ATT = extract(fit_o, "cate"))
  }
  cat("Imputation", i, "done:", format(Sys.time()), "\n")
}

att_ai <- data.frame(); att_odt <- data.frame()
catt_size <- data.frame(); catt_region <- data.frame(); catt_un <- data.frame(); catt_country <- data.frame()
contrasts <- data.frame(); evals <- data.frame()
catt_cap <- data.frame()

# Use of ODTs and practice adoption among non-adopters by macro-region (Section 4.3)
base_region <- sme1 %>%
  filter(to01(AIUse) == 0) %>%
  group_by(region) %>%
  dplyr::summarise(across(all_of(c("ODTUse", outcomes)), ~ mean(to01(.x))))

for (v in outcomes) {
  lab <- outcome_labels[[v]]
  D <- bind_rows(draws_ai[[v]])
  O <- bind_rows(draws_odt[[v]])

  att_ai  <- rbind(att_ai,  data.frame(Outcome = lab, summ_tab(D, "ATT")[, -1]))
  att_odt <- rbind(att_odt, data.frame(Outcome = lab, summ_tab(O, "ATT")[, -1]))
  catt_size    <- rbind(catt_size,    data.frame(Outcome = lab, summ_tab(D, "size:")))
  catt_region  <- rbind(catt_region,  data.frame(Outcome = lab, summ_tab(D, "region:")))
  catt_un      <- rbind(catt_un,      data.frame(Outcome = lab, summ_tab(D, "un:")))
  catt_country <- rbind(catt_country, data.frame(Outcome = lab, summ_tab(D, "country:")))

  ctr <- list(
    "Micro - Medium" = D[["size:Micro"]] - D[["size:Medium"]],
    "Small - Medium" = D[["size:Small"]] - D[["size:Medium"]])
  for (g in region_order[-1]) {
    ctr[[paste(g, "- Northern Europe")]] <- D[[paste0("region:", g)]] - D[["region:Northern Europe"]]
  }
  for (nm in names(ctr)) {
    contrasts <- rbind(contrasts, data.frame(Outcome = lab, Contrast = nm, t(summ(ctr[[nm]])),
                                             P_pos = mean(ctr[[nm]] > 0)))
  }

  C <- bind_rows(draws_cap[[v]])
  for (cv in names(cap_vars)) {
    yes <- C[[paste0("cap:", cv, ":Yes")]]
    no <- C[[paste0("cap:", cv, ":No")]]
    catt_cap <- rbind(catt_cap, data.frame(
      Outcome = lab, Indicator = cap_vars[[cv]], Group = c("Yes", "No", "Yes - No"),
      rbind(summ(yes), summ(no), summ(yes - no)),
      P_pos = c(mean(yes > 0), mean(no > 0), mean(yes > no)), row.names = NULL))
  }

  p0 <- mean(unlist(y0_ai[[v]]))
  s <- summ(D$ATT)
  rr <- (p0 + s[["est"]]) / p0
  rr_lo <- (p0 + s[["lo"]]) / p0
  evals <- rbind(evals, data.frame(Outcome = lab, p0 = p0, RD = s[["est"]], RD_lo = s[["lo"]],
                                   RR = rr, RR_lo = rr_lo, E_point = evalue(rr), E_ci = evalue(rr_lo)))
}

country_n <- dm1 %>%
  group_by(country) %>%
  dplyr::summarise(treated = sum(to01(AIUse) == 1), matched_controls = sum(to01(AIUse) == 0))

tr1 <- dm1[to01(dm1$AIUse) == 1, ]
cap_n <- data.frame(Indicator = unname(cap_vars),
                    treated_yes = sapply(names(cap_vars), function(v) sum(cap_high(tr1, v))),
                    treated_no = sapply(names(cap_vars), function(v) sum(!cap_high(tr1, v))),
                    row.names = NULL)

bal <-bal.tab(m1, binary = "std", un = TRUE)
smd <- data.frame(variable = rownames(bal$Balance),
                  SMD_before = bal$Balance$Diff.Un,
                  SMD_after = bal$Balance$Diff.Adj)

ps_overlap <- data.frame(
  sample = rep(c("Before matching", "After matching"), each = 2),
  group = rep(c("AI adopters", "Non-adopters"), 2),
  rbind(summary(m1$distance[to01(sme1$AIUse) == 1]),
        summary(m1$distance[to01(sme1$AIUse) == 0]),
        summary(dm1$distance[to01(dm1$AIUse) == 1]),
        summary(dm1$distance[to01(dm1$AIUse) == 0])),
  check.names = FALSE)

tab_cat <- function(v, lab) {
  t <- table(as.character(sme1[[v]]))
  data.frame(Variable = lab, Category = names(t), N = as.integer(t), pct = round(100 * as.integer(t) / nrow(sme1), 2))
}
tab_num <- function(x, lab) data.frame(Variable = lab, Category = c("Mean", "Standard deviation"), N = c(mean(x), sd(x)), pct = NA)
descriptives <- rbind(
  tab_cat("DimGroup", "Firm size"),
  tab_cat("region", "Region"),
  tab_cat("sector_final", "Sector"),
  tab_cat("ODTUse", "Other digital technologies use"),
  tab_cat("AIUse", "AI use"),
  tab_num(sme1$ActYr, "Firm age"),
  tab_num(exp(sme1$Turn) - 1, "Annual sales turnover"),
  tab_num(sme1$Dim, "Number of employees"),
  data.frame(Variable = "Total sample size", Category = "", N = nrow(sme1), pct = 100))

write.csv(descriptives, file.path(out_dir, "descriptives.csv"), row.names = FALSE)
write.csv(match_tab,    file.path(out_dir, "matching_summary.csv"), row.names = FALSE)
write.csv(smd,          file.path(out_dir, "balance_smd.csv"), row.names = FALSE)
write.csv(ps_overlap,   file.path(out_dir, "ps_overlap.csv"), row.names = FALSE)
write.csv(country_n,    file.path(out_dir, "country_n.csv"), row.names = FALSE)
write.csv(att_ai,       file.path(out_dir, "att_ai.csv"), row.names = FALSE)
write.csv(att_odt,      file.path(out_dir, "att_odt.csv"), row.names = FALSE)
write.csv(catt_size,    file.path(out_dir, "catt_size.csv"), row.names = FALSE)
write.csv(catt_region,  file.path(out_dir, "catt_region.csv"), row.names = FALSE)
write.csv(catt_un,      file.path(out_dir, "catt_region_un.csv"), row.names = FALSE)
write.csv(catt_country, file.path(out_dir, "catt_country.csv"), row.names = FALSE)
write.csv(contrasts,    file.path(out_dir, "contrasts.csv"), row.names = FALSE)
write.csv(base_region,  file.path(out_dir, "baseline_region.csv"), row.names = FALSE)
write.csv(catt_cap,     file.path(out_dir, "catt_capability.csv"), row.names = FALSE)
write.csv(cap_n,        file.path(out_dir, "capability_n.csv"), row.names = FALSE)
write.csv(evals,        file.path(out_dir, "evalues.csv"), row.names = FALSE)
write.csv(diag_tab,     file.path(out_dir, "bart_diagnostics.csv"), row.names = FALSE)
write.csv(ppc_tab,      file.path(out_dir, "posterior_predictive.csv"), row.names = FALSE)

df_hist <- sme1 %>%
  select(all_of(outcomes)) %>%
  pivot_longer(everything(), names_to = "var", values_to = "value") %>%
  dplyr::mutate(Value = ifelse(to01(value) == 1, "Yes", "No"),
         label = outcome_labels[var]) %>%
  dplyr::count(label, Value) %>%
  group_by(label) %>%
  dplyr::mutate(Percent = n / sum(n) * 100)

p_hist <- ggplot(df_hist, aes(x = label, y = Percent, fill = Value)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(y = "Percentage", x = "", fill = "Practice adopted") +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  theme_bw() +
  theme(axis.text.y = element_text(face = "bold", size = 11),
        panel.grid.major.y = element_blank(),
        legend.position = "top")
ggsave(file.path(out_dir, "fig1_outcomes.png"), p_hist, width = 10, height = 6, dpi = 300)

p_bal <- love.plot(m1, binary = "std", thresholds = c(m = .1),
                   sample.names = c("Unmatched", "Matched"), position = "top",
                   shapes = c("circle", "triangle"), colors = c("tomato3", "deepskyblue2")) +
  labs(x = "Standardized Mean Differences", title = "") +
  theme_light() +
  theme(legend.position = "top", axis.text = element_text(size = 14), axis.title = element_text(size = 14))
ggsave(file.path(out_dir, "fig3_balance.pdf"), p_bal, width = 12, height = 8)

p_ps <- bal.plot(m1, var.name = "distance", which = "both", type = "density",
                 sample.names = c("Unmatched", "Matched")) +
  labs(x = "Propensity score", title = "") +
  theme_light()
ggsave(file.path(out_dir, "figS_ps_overlap.png"), p_ps, width = 10, height = 5, dpi = 300)

map_df <- catt_country %>%
  dplyr::mutate(group = recode(group, "The Netherlands" = "Netherlands", "Czech Republic" = "Czechia",
                        "Cyprus (Republic)" = "Cyprus"),
         Outcome = factor(Outcome, levels = outcome_labels))
europe <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(continent == "Europe" | admin == "Cyprus")
map_long <- europe %>%
  left_join(map_df, by = c("admin" = "group"), relationship = "many-to-many") %>%
  filter(!is.na(Outcome))

p_map <- ggplot(map_long) +
  geom_sf(aes(fill = est), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "mako", direction = -1, na.value = "grey90") +
  coord_sf(xlim = c(-10, 30), ylim = c(35, 72), expand = FALSE) +
  facet_wrap(~ Outcome, ncol = 2, labeller = label_wrap_gen(35)) +
  labs(fill = "CATT") +
  theme_bw() +
  theme(strip.text = element_text(face = "bold", size = 11), panel.grid = element_blank(),
        axis.text = element_blank(), axis.ticks = element_blank(),
        strip.background = element_rect(fill = "grey85"), legend.position = "bottom")
ggsave(file.path(out_dir, "fig4_country_map.png"), p_map, width = 12, height = 13, dpi = 300)

forest <- function(df, levels, file, h) {
  df <- df %>% dplyr::mutate(group = factor(group, levels = rev(levels)),
                      Outcome = factor(Outcome, levels = outcome_labels))
  p <- ggplot(df, aes(x = est, y = group)) +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.25, linewidth = 0.8) +
    geom_point(size = 2.5) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    facet_wrap(~ Outcome, ncol = 2, labeller = label_wrap_gen(40)) +
    labs(x = "CATT (95% credible interval)", y = "") +
    theme_bw() +
    theme(strip.text = element_text(face = "bold", size = 10), axis.text.y = element_text(size = 10))
  ggsave(file.path(out_dir, file), p, width = 11, height = h, dpi = 300)
}
forest(catt_region, region_order, "fig5_region_forest.png", 7)
forest(catt_size, size_order, "figS_size_forest.png", 5)
forest(catt_un, un_order, "figS_region_un_forest.png", 5)
