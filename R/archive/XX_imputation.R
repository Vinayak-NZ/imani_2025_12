meth <- make.method(analytic_data)
pred <- make.predictorMatrix(analytic_data)

no_impute_vars <- c(
  "pd_diagnosis",
  "m1_sex",
  "m2_education",
  "m3_age",
  "m4_p1_comorb_scaled",
  "m4_p2_adl_scaled",
  "m4_p3_bmi_scaled",
  "fallnum"   # ID variable (if present)
)

meth[no_impute_vars] <- ""

pred[, "pd_diagnosis"] <- 0

imp <- mice(
  analytic_data,
  m = 20,
  method = "pmm",
  seed = 123
)
