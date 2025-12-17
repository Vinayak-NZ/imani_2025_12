## ---- process-data

# pd-marker

pd_subset$pd_diagnosis <- 1

pd_subset <- pd_subset[, c("fallnum", "pd_diagnosis")]

# co-morbidity-marker

data_input_full$anzphy_14 <- as.numeric(data_input_full$anzphy_14)

# adl-marker

adl_vars <- c(
  "hc511_1","hc511_2","hc511_3","hc511_4","hc511_5",
  "hc511_6","hc511_7","hc511_8","hc511_9","hc511_10",
  "hc511_11","hc511_12","hc511_13","hc511_14","hc511_15"
)

adl_binary <- data_input_full[, c("fallnum", adl_vars)]
adl_binary[, adl_vars] <- ifelse(adl_binary[, adl_vars] < 3, 1, 0)

adl_binary$adl_count <- rowSums(adl_binary[, adl_vars], na.rm = TRUE)

adl_binary <- adl_binary[, c("fallnum", "adl_count")]

# education-marker

data_input_full$education <- 
  ifelse(data_input_full$hc27 %in% c(1, 2, 9), 1, 
         ifelse(data_input_full$hc27 %in% c(3, 4, 5), 2, 
                ifelse(data_input_full$hc27 %in% c(6, 7), 3, NA)))

# bmi-marker

data_input_full$bmi_14 <- as.numeric(data_input_full$bmi_14)

# merge-data

data_input_pd_marker <- merge(data_input_full, pd_subset, by = "fallnum", all = TRUE)

data_input_pd_marker$pd_diagnosis <- 
  ifelse(is.na(data_input_pd_marker$pd_diagnosis), 0, 
         data_input_pd_marker$pd_diagnosis)

data_input_matching_vars <- 
  merge(data_input_pd_marker, adl_binary, by = "fallnum", all = TRUE)

# create-matching-vars

data_input_matching_vars$m1_sex <- data_input_matching_vars$hc1

data_input_matching_vars$m2_education <- data_input_matching_vars$education

data_input_matching_vars$m3_age <- 2025 - as.numeric(data_input_matching_vars$hc2_3)

data_input_matching_vars$m4_p1_comorb <- data_input_matching_vars$anzphy_14

data_input_matching_vars$m4_p2_adl <- data_input_matching_vars$adl_count

data_input_matching_vars$m4_p3_bmi <- data_input_matching_vars$bmi_14




