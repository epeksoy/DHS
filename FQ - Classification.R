library(stylo)
setwd("~/corpusall/corpus")

################## 2. CLASSIFICATION ############################
tokenized.texts = load.corpus.and.parse(files = "all", ngram.size = 1)

f1_all <- c()
acc_all <- c()
method <- "delta" # "svm" or "nsc" (change this to switch between methods)

# Define the sequence for head values
head_values <- seq(100, 1000, by = 100) # (beware of the computation time)

# Initialize an empty list to store confusion matrices
conf_matrix_list <- list()

# Loop through the head values
for (head_value in head_values) {
  
  # Generate features list with the current head value
  features <- make.frequency.list(tokenized.texts, head = head_value)
  
  # Create the table of frequencies
  data <- make.table.of.frequencies(tokenized.texts, features, relative = TRUE)
  
  # Perform cross-validation
  results <- crossv(training.set = data, cv.mode = "leaveoneout", classification.method = method)
  
  # assess the quality of the model 
  get_performance <- performance.measures(results)
  
  # from the above object, pick the f1 score only
  get_f1 <- get_performance$avg.f
  
  # independently, pick the accuracy score
  acc <- get_performance$accuracy
  
  # get the confusion matrix
  get_conf_matrix <- results[["confusion_matrix"]]
  
  # collect the f1 scores in each iteration
  f1_all <- c(f1_all, get_f1)
  
  # collect the accuracy
  acc_all <- c(acc_all, acc)
  
  # collect the confusion matrix in a list
  conf_matrix_list[[as.character(head_value)]] <- get_conf_matrix
  
  print(paste("Finished head value:", head_value))
  
}

# combine head_values, f1_all and acc_all into a data frame
result_delta <- data.frame(head_values, f1_all, acc_all)
result_svm <- data.frame(head_values, f1_all, acc_all)
result_nsc <- data.frame(head_values, f1_all, acc_all)

saveRDS(result_delta, file = "result_delta.RDS") # Save Delta f1 and acc scores
saveRDS(result_svm, file = "result_svm.RDS") # Save SVM f1 and acc scores
saveRDS(result_nsc, file = "result_nsc.RDS") # Save NSC f1 and acc scores
saveRDS(conf_matrix_list, file = "conf_matrix_delta.RDS") # Save Delta confusion matrices
saveRDS(conf_matrix_list, file = "conf_matrix_svm.RDS") # Save SVM confusion matrices
saveRDS(conf_matrix_list, file = "conf_matrix_nsc.RDS") # Save NSC confusion matrices

readRDS("~/result_delta.RDS") # read Delta f1 and acc scores
readRDS("~/result_svm.RDS") # read SVM f1 and acc scores
readRDS("~/result_nsc.RDS") # read NSC f1 and acc scores

# Load necessary libraries
library(ggplot2)
library(dplyr)

# Adding an identifier column to each data frame
result_delta <- result_delta %>% mutate(method = "Delta")
result_svm <- result_svm %>% mutate(method = "SVM")
result_nsc <- result_nsc %>% mutate(method = "NSC")

# Combine the data frames into one
combined_results <- bind_rows(result_delta, result_svm, result_nsc)

# Plotting
ggplot(combined_results, aes(x = head_values, y = f1_all, shape = method, color = method)) +
  geom_line() +
  geom_point() +
  labs(title = "Comparison of F1 values by mfw",
       x = "mfw",
       y = "F1 Value") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title = element_text(face = "bold")
  ) +
  guides(color = guide_legend("Method"), shape = guide_legend("Method"))



# Plotting without outliers and focusing only on method and f1_all
ggplot(combined_results, aes(x = method, y = f1_all, fill = method)) +
  geom_boxplot(alpha = 0.7) +  # Slight transparency for the boxplots
  labs(title = "Comparison of F1 values across methods",
       subtitle = "Delta, NSC, and SVM",
       x = "Method",
       y = "F1 Value",
       fill = "Method") +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title = element_text(face = "bold"),
    legend.position = "none"
  )

