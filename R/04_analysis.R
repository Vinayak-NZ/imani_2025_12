## ---- comparison-test

outcome_vars <- c(
  "hc501", "hc503b", 
  "depressiv_14", "stress_14", "lone6_14", 
  "lz_14", "sf36_14", 
  "hc507", "hc510"
)

results <- lapply(outcome_vars, function(v) {
  
  dat <- analytic_data[, c("pd_diagnosis", v)]
  dat <- dat[complete.cases(dat), ]
  
  wt <- wilcox.test(
    dat[[v]] ~ dat$pd_diagnosis,
    exact = FALSE
  )
  
  cd <- cliff.delta(
    dat[[v]] ~ dat$pd_diagnosis
  )
  
  data.frame(
    outcome      = v,
    W            = as.numeric(wt$statistic),
    p_raw        = wt$p.value,
    cliffs_delta = cd$estimate,
    cd_magnitude = cd$magnitude
  )
})

results_df <- do.call(rbind, results)

label_map <- c(
  hc501       = "Self-rated health (hc501)",
  hc503b      = "Constant or recurring pain in last 4 weeks (hc503b)",
  depressiv_14= "Depression (ADS/CES-D short), 2014 (depressiv_14)",
  stress_14   = "Perceived stress scale, 2014 (stress_14)",
  lone6_14    = "Loneliness (6-item), 2014 (lone6_14)",
  lz_14       = "Satisfaction with life, 2014 (lz_14)",
  sf36_14     = "SF-36 total score, 2014 (sf36_14)",
  hc507       = "Vision problems reading newspaper (hc507)",
  hc510       = "Hearing problems in groups >4 (hc510)"
)

# add labels
results_df$label <- unname(label_map[results_df$outcome])

# optional: add sample sizes used in each test (after complete-cases)
get_ns <- function(v) {
  dat <- analytic_data[, c("pd_diagnosis", v)]
  dat <- dat[complete.cases(dat), ]
  c(
    n_PD = sum(dat$pd_diagnosis == 1),
    n_HC = sum(dat$pd_diagnosis == 0)
  )
}

ns_mat <- t(vapply(outcome_vars, get_ns, numeric(2)))
results_df$n_PD <- ns_mat[, "n_PD"]
results_df$n_HC <- ns_mat[, "n_HC"]

# APA-ish p formatting
fmt_p <- function(p) {
  ifelse(p < .001, "< .001", sprintf("%.3f", p))
}

results_df$p_raw_fmt <- fmt_p(results_df$p_raw)
results_df$p_fdr     <- p.adjust(results_df$p_raw, method = "BH")
results_df$p_fdr_fmt <- fmt_p(results_df$p_fdr)

# round effect size nicely
results_df$cliffs_delta <- round(results_df$cliffs_delta, 2)

# select + order columns for the table
apa_table <- results_df[, c(
  "label", "n_PD", "n_HC", "W", "cliffs_delta", "cd_magnitude", "p_raw_fmt", "p_fdr_fmt"
)]

# nicer column names
names(apa_table) <- c(
  "Outcome", "n (PD)", "n (HC)", "W", "Cliff's δ", "Magnitude", "p", "p (FDR)"
)

apa_table

results_table <- 
  knitr::kable(
    apa_table,
    format = "html",
    caption = "Group comparisons (Wilcoxon rank-sum)."
  )

writeLines(results_table, "output/primary_results.html")
