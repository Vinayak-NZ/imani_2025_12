## ---- match-cases

# construct-distance-measure

data_input_matching_vars$m4_p1_comorb_scaled <- 
  scale(data_input_matching_vars$m4_p1_comorb)[,1]

data_input_matching_vars$m4_p2_adl_scaled <- 
  scale(data_input_matching_vars$m4_p2_adl)[,1]

data_input_matching_vars$m4_p3_bmi_scaled <- 
  scale(data_input_matching_vars$m4_p3_bmi)[,1]

dist_vars <- 
  c("m4_p1_comorb_scaled", "m4_p2_adl_scaled", "m4_p3_bmi_scaled")

matrix_m3 <- 
  as.matrix(data_input_matching_vars[, dist_vars])

cov_mat <- 
  cov(matrix_m3, use = "complete.obs")

inv_cov <- 
  solve(cov_mat)

# match-cases

key_vars <- c("fallnum", 
              "m1_sex", 
              "m3_age", 
              "m4_p1_comorb_scaled", 
              "m4_p2_adl_scaled", 
              "m4_p3_bmi_scaled")

pd_df <- 
  data_input_matching_vars[data_input_matching_vars$pd_diagnosis == 1, 
                           key_vars]   

pd_df <- 
  pd_df[complete.cases(pd_df), ]

hc_df <- 
  data_input_matching_vars[data_input_matching_vars$pd_diagnosis == 0, 
                           key_vars]

hc_df <- 
  hc_df[complete.cases(hc_df), ]

set.seed(555)

hc_pool <- hc_df
pd_order <- sample(seq_len(nrow(pd_df)))

matches <- vector("list", length(pd_order))

for (i in seq_along(pd_order)) {
  
  pd_row <- pd_df[pd_order[i], ]
  
  pd_sex <- pd_row$m1_sex
  pd_edu <- pd_row$m2_education
  pd_age <- pd_row$m3_age
  
  subset_01 <- hc_pool[hc_pool$m1_sex == pd_sex, ]

  subset_02 <- subset_01[abs(subset_01$m3_age - pd_age) <= 3, ]

  if (nrow(subset_02) == 0) {
    matches[[i]] <- data.frame(
      pd_fallnum = pd_row$fallnum,
      hc_fallnum = NA,
      stringsAsFactors = FALSE
    )
    next
  }
  
  dist_vars <- c("m4_p1_comorb_scaled", "m4_p2_adl_scaled", "m4_p3_bmi_scaled")
  
  pd_vec <- as.numeric(pd_row[dist_vars])
  
  distances <- apply(subset_02[, dist_vars], 1, function(hc_vec) {
    hc_vec <- as.numeric(hc_vec)
    mahal_dist(pd_vec, hc_vec, inv_cov)
  })
  
  best_i <- unname(which.min(distances))
  best_hc <- subset_02[best_i, ]

  matches[[i]] <- data.frame(
    pd_fallnum = pd_row$fallnum,
    hc_fallnum = best_hc$fallnum,
    distance  = min(distances, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
  
  hc_pool <- hc_pool[hc_pool$fallnum != best_hc$fallnum, ]
  
}

# create-analytic-dataset

matches_df <- do.call(rbind, matches)

group_pd <- matches_df[, "pd_fallnum"]

group_hc <- matches_df[, "hc_fallnum"]

analytic_data_pd <- 
  data_input_matching_vars[data_input_matching_vars$fallnum %in% group_pd, ]

analytic_data_hc <- 
  data_input_matching_vars[data_input_matching_vars$fallnum %in% group_hc, ]

analytic_data <- rbind(analytic_data_pd, analytic_data_hc)
