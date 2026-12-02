# Load Heimdall and the built-in synthetic data stream.
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the univariate stream and derive the binary monitored signal.
data(st_drift_examples)
df <- st_drift_examples$uv_vct_real_drift

# Plot the stream, coloured by the target.
plot(x=seq_len(nrow(df)), y=df$serie, col=df$target)

# Define features
features <- c('serie')

## Force Target as Factor
target <- 'target'
df[paste0(target)] <- factor(df[[target]])
slevels <- levels(df[[target]])

# Model threshold
th <- 0.5

# Simulation parameters
batch_size <- 50
warmup_size <- batch_size * 2
# Define the adp_retrain model
model <- adp_retrain(
  model=daltoolbox::cla_dtree(target, slevels), # Naive Bayes Classifier
  drift_method=dfr_multi_criteria(list(ph=dfr_page_hinkley(target_feat='serie'), kswin=dfr_kswin(target_feat='serie', window_size=100, stat_size=50, alpha=0.0001)), combination='or'), # Using Page-Hinkley or KSWIN
  norm_class=nrm_memory(norm_class = daltoolbox::minmax()), # Normalization with MinMax
  warmup_size=warmup_size, # Warmup size used to train models
  incremental_memory=FALSE, # Do not force retrain in each batch
  class_balance='inactive', # No class balancing
  target_uni_drifter=FALSE, # Uses each features individually
  active_warmup = FALSE, # Only trains when warmup_size rows are available
  verbose=TRUE # Shows status messages
)

 # Simulation
sim <- daltoolbox::fit(stream_prediction(model, features=features, target=target, batch_size=batch_size, th=th), df)
results <- sim$results[, setdiff(names(sim$results), "elapsed")]

# Print the results of each batch and the batches where a drift was reported.
results

# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
plot(x=seq_len(nrow(df)), y=df$serie, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
