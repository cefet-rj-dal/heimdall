# Load Heimdall and the built-in synthetic data stream.
library(daltoolboxdp)
library(heimdall)

# Fix the seed to make the example reproducible.
seed <- 1
set.seed(seed)

# Load the univariate stream and derive the binary monitored signal.
data(st_drift_examples)
df <- st_drift_examples$mv_vct_real_drift

# Plot the binary stream monitored by ADWIN.
plot(x=seq_len(nrow(df)), y=df$serie1, col=df$target)

# Define features
features <- c('serie1', 'serie2')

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
  drift_method=dfr_aedd(
    encoding_size=1, ae_class=daltoolboxdp::autoenc_ed, criteria='psi', threshold=0.1, 
    monitoring_step=batch_size), # Using AEDD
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

# Print the positions where DDM detected drift.
results

# Calculate metrics
print(paste('Precision', sim$summary$precision, 'Recall', sim$summary$recall, 'F1', sim$summary$f1, 'Accuracy', sim$summary$accuracy))
plot(x=seq_len(nrow(df)), y=df$serie1, col=as.numeric(df[[target]]))
abline(v=250, col='blue', lty=2)
for (drift_index in sim$drifts) {
  abline(v=drift_index*batch_size, col='red', lty=2)
}
