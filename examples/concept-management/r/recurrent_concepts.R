# Load Heimdall and daltoolbox (for the base classifier).
library(heimdall)
library(daltoolbox)

# Fix the seed to make the example reproducible.
set.seed(1)

# Build a synthetic stream with a recurring regime: A -> B -> A.
# Each regime has its own feature shift and its own decision boundary, so a model
# trained for A does not fit B and vice versa.
gen_regime <- function(regime, n = 100) {
  x1 <- runif(n, -1, 1) + if (regime == "B") 0.8 else 0
  x2 <- runif(n, -1, 1)
  positive <- if (regime == "A") x2 > 0.3 else x2 < -0.3
  data.frame(x1 = x1, x2 = x2, target = factor(positive, levels = c(FALSE, TRUE)))
}

regimes <- rep(c("A", "B", "A"), each = 3)   # 9 batches of 100 rows (A,A,A,B,B,B,A,A,A)
batches <- lapply(regimes, gen_regime, n = 100)

features <- c("x1", "x2")
target   <- "target"
slevels  <- levels(batches[[1]]$target)

# A helper that streams the batches through a model with stream_prediction and
# records, per batch, which concept answered (its id) and the F1.
run_stream <- function(model) {
  df <- do.call(rbind, batches)
  sim <- daltoolbox::fit(stream_prediction(model, features = features, target = target, batch_size = 100), df)
  res <- sim$results
  concept <- if ("concept" %in% names(res)) res$concept else rep(NA_integer_, nrow(res))
  data.frame(batch = res$batch, regime = regimes,
             concept = concept, f1 = round(res$f1, 3))
}

# REMIND-I: recurrent-concept model with a PSI selector and a small pool.
remind <- recurrent_incremental(
  method         = cla_nb(target, slevels),
  train_size     = 250,
  numerical_cols = features,
  n_slots        = 4,
  n_tiles        = 5
)
res_remind <- run_stream(remind)
res_remind

# Baseline: a single incrementally trained model (no concept reuse).
baseline <- adapt_incremental(
  method     = cla_nb(target, slevels),
  train_size = 250
)
res_base <- run_stream(baseline)
res_base

# The recurrent model reuses a concept when regime A returns: the concept id
# that served the first A block reappears in the last A block. The baseline
# keeps a single concept the whole time.
cat("REMIND-I  concept ids:", paste(res_remind$concept, collapse = " "), "\n")
cat("baseline  concept ids:", paste(res_base$concept, collapse = " "), "\n")
