## ---- output-var-labels

var_labels <- data.frame(
  variable = names(data_input_full),
  label = attr(data_input_full, "variable.labels"),
  stringsAsFactors = FALSE
)

write.csv(var_labels, "output/variable_names_and_labels.csv", row.names = FALSE)
