## ---- match-observations

pd_df <- 
  data_input_matching_vars[data_input_matching_vars$pd_diagnosis == 1, ]   

pd_df <- 
  pd_df[!is.na(dist_vars), ]

hc_df <- 
  data_input_matching_vars[data_input_matching_vars$pd_diagnosis == 0, ]

hc_df <- 
  pd_df[!is.na(dist_vars), ]

pd_df_test <- pd_df[1, ]

pd_df_test_sex <- pd_df_test$m1_sex

pd_df_test_education <- pd_df_test$m2_education

pd_df_test_age <- pd_df_test$m3_age

subset_01 <- hc_df[hc_df$m1_sex == pd_df_test_sex, ]

subset_02 <- subset_01[is.na(subset_01$m2_education), ]

subset_03 <- subset_02[abs(subset_02$m3_age - pd_df_test_age) <= 3, ]

dist_vars <- c("m4_p1_comorb_scaled", "m4_p2_adl_scaled", "m4_p3_bmi_scaled")

pd_vec <- as.numeric(pd_df_test[dist_vars])

distances <- 
  apply(subset_03[, dist_vars], 1, function(hc_vec) {
  hc_vec <- as.numeric(hc_vec)
  mahal_dist(pd_vec, hc_vec, inv_cov)
})

best_match <- which.min(distances)

best_hc_index <- unname(best_match)
best_hc_id    <- names(best_match)

best_hc <- subset_03[best_hc_index, ]
