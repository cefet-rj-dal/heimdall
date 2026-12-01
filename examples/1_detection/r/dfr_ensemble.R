# Load daltoolbox and Heimdall.
library(daltoolbox)
library(heimdall)

# Fix the seed for reproducibility.
set.seed(1)

# Load the synthetic univariate stream.
data(st_drift_examples)
serie <- st_drift_examples$uv_virtual_drift

# Define the ensemble members.
members_crisp <- list(
  ph = dfr_page_hinkley(target_feat = "serie"),
  kswin = dfr_kswin(target_feat = "serie", seed = 1),
  adwin = dfr_adwin(target_feat = "serie")
)
members_fuzzy <- list(
  ph = dfr_page_hinkley(target_feat = "serie"),
  kswin = dfr_kswin(target_feat = "serie", seed = 1),
  adwin = dfr_adwin(target_feat = "serie")
)

# Run crisp majority (tolerance = 0) and fuzzy majority (tolerance = 50).
crisp <- fit(dfr_ensemble(members_crisp, voting = "majority", tolerance = 0), serie)
fuzzy <- fit(dfr_ensemble(members_fuzzy, voting = "majority", tolerance = 50), serie)
print(crisp$events)
print(fuzzy$events)

# Plot the stream with fuzzy ensemble detections overlaid.
plot(seq_len(nrow(serie)), serie$serie,
     xlab = "Observation", ylab = "serie", main = "dfr_ensemble (FEDD) detections")
for (idx in fuzzy$events) {
  abline(v = idx, col = "red", lty = 2)
}

print(paste("Successfull run at", Sys.time()))
