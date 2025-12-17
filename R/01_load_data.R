## ---- load-data

data_input_full <- read.spss("input/full_data.sav", 
                             use.value.labels = FALSE,
                             to.data.frame = TRUE)

pd_subset <- read.csv("input/pd_subset.csv")
