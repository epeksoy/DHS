library(stylo)
getwd()
setwd("~/corpusall/corpus")
tokenized.texts = load.corpus.and.parse(files = "all", ngram.size = 1)
features = make.frequency.list(tokenized.texts, head = 2000)
data = make.table.of.frequencies(tokenized.texts, features, relative = TRUE)
grep("Johnson", rownames(data))
grep("Disputed", rownames(data))
grep("Lennox", rownames(data))
rm(features, data, tokenized.texts)

########################## 2. GENERAL IMPOSTERS METHOD ############################
########## DELTA DISTANCE ################
distance = "delta"
tokenized.texts = load.corpus.and.parse(files = "all", ngram.size = 1)
# Create a sequence from 100 to 2000 with a step of 100
head_values <- seq(100, 2000, 100)

# Create an empty list to save the results from the GI
imposters_result_delta <- list()

# Iterate over each value in the head_coverage sequence
for (head_value in head_values) {
  # Generate the features list with the current head value
  features <- make.frequency.list(tokenized.texts, head = head_value)
  
  # Create the table of frequencies with the current features list
  data <- make.table.of.frequencies(tokenized.texts, features, relative = TRUE)
  
  # Perform the imposters method and summarize the results
  result <- imposters(
    reference.set = data[-c(158),],
    test = data[c(158),],
    #candidate.set = candidate, 
    distance = distance, 
    iterations = 100
  )
  # Save the result in the imposters_result list
  imposters_result_delta[[as.character(head_value)]] <- result
  # Print the current result to verify incremental updates
  print(paste("Finished head value:", head_value))
}

########## WURZBURG DISTANCE ################
rm(features, data, tokenized.texts)
distance = "wurzburg"
tokenized.texts = load.corpus.and.parse(files = "all", ngram.size = 1)
# Create a sequence from 100 to 2000 with a step of 100
head_values <- seq(100, 2000, 100)

# Create an empty list to save the results from the GI
imposters_result_wurzburg <- list()

# Iterate over each value in the head_coverage sequence
for (head_value in head_values) {
  # Generate the features list with the current head value
  features <- make.frequency.list(tokenized.texts, head = head_value)
  
  # Create the table of frequencies with the current features list
  data <- make.table.of.frequencies(tokenized.texts, features, relative = TRUE)
  
  # Perform the imposters method and summarize the results
  result <- imposters(
    reference.set = data[-c(158),], 
    test = data[c(158),], 
    #candidate.set = candidate, 
    distance = distance, 
    iterations = 100
  )
  # Save the result in the imposters_result list
  imposters_result_wurzburg[[as.character(head_value)]] <- result
  # Print the current result to verify incremental updates
  print(paste("Finished head value:", head_value))
}

########## EDER DISTANCE ################
rm(features, data, tokenized.texts)
distance = "eder"
tokenized.texts = load.corpus.and.parse(files = "all", ngram.size = 1)

# Create a sequence from 100 to 1000 with a step of 100
head_values <- seq(100, 2000, 100)

# Create an empty list to save the results from the GI
imposters_result_eder <- list()

# Iterate over each value in the head_coverage sequence
for (head_value in head_values) {
  # Generate the features list with the current head value
  features <- make.frequency.list(tokenized.texts, head = head_value)
  
  # Create the table of frequencies with the current features list
  data <- make.table.of.frequencies(tokenized.texts, features, relative = TRUE)
  
  # Perform the imposters method and summarize the results
  result <- imposters(
    reference.set = data[-c(158),], 
    test = data[c(158),],
    #candidate.set = candidate, 
    distance = distance, 
    iterations = 100
  )
  
  # Save the result in the imposters_result list
  imposters_result_eder[[as.character(head_value)]] <- result
  # Print the current result to verify incremental updates
  print(paste("Finished head value:", head_value))
}

rm(features, data, tokenized.texts)

# Print the results
saveRDS(imposters_result_delta, file = "imposters_result_delta.rds")
saveRDS(imposters_result_wurzburg, file = "imposters_result_wurzburg.rds")
saveRDS(imposters_result_eder, file = "imposters_result_eder.rds")

# Load the results
readRDS("~/imposters_result_delta.RDS") # read imposters scores
readRDS("~/imposters_result_svm.RDS") # read imposters scores
readRDS("~/imposters_result_nsc.RDS") # read imposters scores

# convert imposter_result_delta to a data frame
imposters_df_delta <- do.call(rbind, lapply(imposters_result_delta, function(x) as.data.frame(t(x))))
imposters_df_wurzburg <- do.call(rbind, lapply(imposters_result_wurzburg, function(x) as.data.frame(t(x))))
imposters_df_eder <- do.call(rbind, lapply(imposters_result_eder, function(x) as.data.frame(t(x))))


# Combine the extracted columns into a new data frame
combined_johnson_df <- data.frame(
  Delta = imposters_df_delta[ , "Johnson"],
  Wurzburg = imposters_df_wurzburg[ , "Johnson"],
  Eder = imposters_df_eder[ , "Johnson"]
)
rownames(combined_johnson_df) <- rownames(imposters_df_delta)

combined_lennox_df <- data.frame(
  Delta = imposters_df_delta[ , "Lennox"],
  Wurzburg = imposters_df_wurzburg[ , "Lennox"],
  Eder = imposters_df_eder[ , "Lennox"]
)
rownames(combined_lennox_df) <- rownames(imposters_df_delta)

library(tidyr)
# Convert the data frame from wide to long format for easier plotting
combined_johnson_long <- combined_johnson_df %>%
  mutate(mfw = as.numeric(rownames(combined_johnson_df))) %>%  # Convert Row names to numeric
  gather(key = "distance measure", value = "accuracy", Delta, Wurzburg, Eder)

# Convert the data frame from wide to long format for easier plotting
combined_lennox_long <- combined_lennox_df %>%
  mutate(mfw = as.numeric(rownames(combined_lennox_df))) %>%  # Convert Row names to numeric
  gather(key = "distance measure", value = "accuracy", Delta, Wurzburg, Eder)


library(ggplot2)
# Create the line graph using ggplot2
ggplot(combined_johnson_long, aes(x = mfw, y = accuracy, color = `distance measure`, shape = `distance measure`, group = `distance measure`)) +
  geom_line() +
  geom_point() +  # Optional: to add points on the lines
  theme_minimal() +
  labs(
    title = "imposters accuracy scores for Johnson",
    x = "mfw",
    y = "accuracy",
    color = "distance measure"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels if needed


# Create the line graph using ggplot2
ggplot(combined_lennox_long, aes(x = mfw, y = accuracy, color = `distance measure`, shape = `distance measure`, group = `distance measure`)) +
  geom_line() +
  geom_point() +  # Optional: to add points on the lines
  theme_minimal() +
  labs(
    title = "imposters accuracy scores for Lennox",
    x = "mfw",
    y = "accuracy",
    color = "distance measure"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels if needed
