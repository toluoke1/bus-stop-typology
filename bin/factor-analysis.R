
library(readxl)
library(data.table)
library(dplyr)
library(ggplot2)
library(tidyverse)

library(ggplot2)
library(reshape2)
library(psych)
library(caret)

rm (list =ls())

############################################################

#setwd("")

data <- read_csv("../data/tidy/cleaneddata_20251008.csv")

namechange <- read_csv("../data/tidy/field-names.csv")

names(data)
rename_map <- setNames(namechange$NewName, namechange$OldName)
names(data) <- ifelse(names(data) %in% names(rename_map),
                                 rename_map[names(data)],
                                 names(data))

# Remove the target variable before dimensionality reduction
data <- data[, !colnames(data) %in% c("crash", "crash_count",  "crash_countKA", "stop_lat","stop_lon", "Annual Crash Rate", "Annual Crash Rate by AADT", #"crash_rate_raw", "crash_rate_aadt", 
                                    "crash_rate_vmt",  "crash_rate_per_trip", "crash_rate_aadt_btrip",
                                    "crash_rate_pop", "crash_rate_popden",  "rank_aadt", "rank_popden" , "composite_risk_rank")]


# Convert factors to numeric for PCA
bus_data_numeric <- data %>%
  #select(-fid) %>%
  mutate(across(where(is.factor), as.numeric))

# Scale the data (important for PCA and clustering)
scaled_data <- scale(bus_data_numeric)
filtered_data <- scaled_data

# Create empty dataframe to store results
library(psych)
library(dplyr)

# Initialize results list
fa_results <- list()

# Loop through 1 to 16 factors
for (nfactors in 1:20) {
  cat("Running FA for", nfactors, "factors...\n")
  
  tryCatch({
    fa_temp <- fa(filtered_data,
                  nfactors = nfactors,
                  rotate = "oblimin",
                  fm = "ml",
                  scores = "regression")
    
    # Compute AIC manually if not returned
    # AIC = chi-square + 2 * number of parameters (approximation)
    # psych::fa() stores chi-square in $STATISTIC and df in $dof
    AIC_value <- fa_temp$STATISTIC + 2 * fa_temp$dof
    
    # Store key fit indices in a data frame
    fa_results[[nfactors]] <- data.frame(
      Factors = nfactors,
      ChiSq = fa_temp$STATISTIC,
      df = fa_temp$dof,
      p_value = fa_temp$PVAL,
      BIC = fa_temp$BIC,
      AIC = AIC_value,
      TLI = fa_temp$TLI,
      RMSEA = fa_temp$RMSEA[1],      # point estimate
      RMSEA_Lower = fa_temp$RMSEA[2],
      RMSEA_Upper = fa_temp$RMSEA[3],
      RMSR = fa_temp$rms,            # residual-based fit index
      CRMS = fa_temp$RMSEA[2]        # optional comparative RMSEA variant
    )
    
  }, error = function(e) {
    message("Error for ", nfactors, " factors: ", e$message)
  })
}

# Combine all results into one table
fa_summary <- bind_rows(fa_results)


# Round and clean
fa_summary <- fa_summary %>%
  mutate(across(where(is.numeric), ~ round(., 3)))

# Print summary table
print(fa_summary)
fwrite(fa_summary, paste0("fa_summary_oblimin_13_", format(Sys.Date(), "%Y%m%d"), ".csv"))


# Factor Analysis (replace `nfactors` with suggested number from parallel analysis)
fa_result <- fa(filtered_data, 
                #nfactors = 13,          # Adjust based on parallel analysis
                rotate = "oblimin",    # Orthogonal rotation Alternative: rotate="promax","varimax","oblimin"  # Allows correlated factors
                fm = "ml",             # Maximum likelihood estimation
                scores = "regression") # Factor scores  # Alternative: "Bartlett"

eigenvalues <- fa_result$values  # replace with your object
scree_df <- data.frame(Factor = 1:length(eigenvalues), Eigenvalue = eigenvalues)

screeplot <- ggplot(scree_df, aes(x = Factor, y = Eigenvalue)) +
  geom_line(color = "black") +
  geom_point(color = "black") +
  # geom_vline(xintercept = 13, linetype = "dotted", color = "red", size = 1) +
  geom_hline(yintercept = 1, linetype = "solid", color = "blue", linewidth = 1) +
  scale_x_continuous(breaks = seq(0, max(scree_df$Factor), by = 20)) +
  scale_y_continuous(breaks = seq(0, ceiling(max(scree_df$Eigenvalue)), by = 2)) +
  theme_minimal() +
  labs(title = "Scree Plot", x = "Factor", y = "Eigenvalue")
print(screeplot)

ggsave("Scree.png", screeplot, width = 14.3, height = 8.6, units = "in")

#--------------------------------------------------
# Find factors above Kaiser criterion (eigenvalue > 1)
factors_above_kaiser <- which(eigenvalues > 1)
kaiser_cutoff <- length(factors_above_kaiser)

# Define elbow region as ±2 factors from Kaiser criterion
elbow_region_start <- max(1, kaiser_cutoff - 3)
elbow_region_end <- min(length(eigenvalues), kaiser_cutoff + 3)

screeplot <- ggplot(scree_df, aes(x = Factor, y = Eigenvalue)) +
  # Highlight elbow region (±2 from Kaiser criterion) - BEHIND the data
  geom_rect(aes(xmin = elbow_region_start, xmax = elbow_region_end,
                ymin = -Inf, ymax = Inf),
            fill = "orange", alpha = 0.3) +
  
  # Data points and lines on TOP of the shading
  geom_line(color = "black", linewidth = 0.8) +
  geom_point(color = "black", size = 1.5) +
  
  # Kaiser criterion line
  geom_hline(yintercept = 1, linetype = "solid", 
             color = "blue", linewidth = 0.8, alpha = 0.7) +
  
  # Mark boundaries of elbow region
  geom_vline(xintercept = elbow_region_start, linetype = "dashed", 
             color = "orange", linewidth = 0.6, alpha = 0.7) +
  geom_vline(xintercept = elbow_region_end, linetype = "dashed", 
             color = "orange", linewidth = 0.6, alpha = 0.7) +
  geom_vline(xintercept = kaiser_cutoff, linetype = "dashed", 
             color = "blue", linewidth = 0.8, alpha = 0.8) +
  
  # Annotate the regions
  annotate("text", x = kaiser_cutoff+27, y = max(eigenvalues) * 0.9,
           label = paste("Kaiser criterion:", kaiser_cutoff, "factors"),
           color = "blue", size = 8, fontface = "bold") +
  
  annotate("text", x = mean(c(elbow_region_start, elbow_region_end))+17, 
           y = max(eigenvalues) * 0.7,
           label = "Elbow Region",
           color = "darkorange", size = 8, fontface = "bold") +
  
  # Annotate Kaiser criterion
  annotate("text", x = max(scree_df$Factor) * 0.8, y = 1.4,
           label = "Kaiser criterion (eigenvalue = 1)",
           color = "blue", size = 8) +
  
  scale_x_continuous(breaks = seq(0, max(scree_df$Factor), by = 5)) +
  scale_y_continuous(breaks = seq(0, ceiling(max(scree_df$Eigenvalue)), by = 1)) +
  theme_minimal(base_size = 20) +
  labs(#title = "Scree Plot with Kaiser Criterion Elbow Region",
       #subtitle = paste("Factors above Kaiser criterion:", kaiser_cutoff, 
       #                 "\nElbow region: factors", elbow_region_start, "to", elbow_region_end),
       x = "Factor Number", 
       y = "Eigenvalue") +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "darkblue"))

print(screeplot)
ggsave("Scree.png", screeplot, width = 14.3, height = 8.6, units = "in")


# Print summary information
cat("=== Scree Plot Analysis ===\n")
cat("Kaiser criterion cutoff (eigenvalue > 1):", kaiser_cutoff, "factors\n")
cat("Elbow region (Kaiser ±1): factors", elbow_region_start, "to", elbow_region_end, "\n")
cat("Eigenvalues in elbow region:\n")
for(i in elbow_region_start:elbow_region_end) {
  cat("  Factor", i, ": eigenvalue =", round(eigenvalues[i], 3), "\n")
}

#---------------------------------------------------
set.seed(123)  # For reproducibility

fa_result <- fa(filtered_data, 
                nfactors = 13,          # Adjust based on parallel analysis
                rotate = "oblimin",    # Orthogonal rotation Alternative: rotate="promax","varimax","oblimin"  # Allows correlated factors
                fm = "ml",             # Maximum likelihood estimation
                scores = "regression") # Factor scores  # Alternative: "Bartlett"

# Visualize Factor Loadings
fa.diagram(fa_result, main = "Factor Analysis Structure")


# Extract loadings matrix and convert to data frame
loadings <- as.data.frame(unclass(fa_result$loadings))
loadings$Variable <- rownames(loadings)  # Add variable names
fwrite(loadings, paste0("factor_loadings7a_oblimin_13_", format(Sys.Date(), "%Y%m%d"), ".csv"))



# Melt the data for ggplot
loadings_melted <- melt(loadings, id.vars = "Variable", variable.name = "Factor", value.name = "Loading")


# Create factor name mapping
factor_names <- c(
  "ML12" = "Dense Core",
  "ML6" = "Social Equity",
  "ML9" = "Crossing Safety",
  "ML8" = "Social Advantage",
  "ML10" = "Road Width",
  "ML13" = "Crossing Difficulty",
  "ML5" = "Bus Stop Infrastructure",
  "ML11" = "Interstate Highway",
  "ML4" = "Principal Arterial",
  "ML2" = "Major Connector", #Major Collector
  "ML1" = "Minor Arterial",
  "ML3" = "Road Condition",
  "ML7" = "Minor Connector" #"Minor Collector"
)


# 4. Visualize Key Loadings
# Plot top 5 variables per factor
library(ggplot2)
#________________________________________________________________________________________
my_theme <- theme_minimal(base_size = 20, base_family = "sans") 


top_vars <- loadings_melted %>%
  group_by(Factor) %>%
  slice_max(order_by = abs(Loading), n = 4) %>%
  ungroup()

top_vars <- top_vars %>%
  mutate(Factornames = paste(Factor, "-", factor_names[Factor]))

Loads <- ggplot(top_vars, aes(x = reorder(Variable, Loading), y = Loading, fill = Loading > 0)) +
  geom_col(width = 0.7) +
  coord_flip() +
  facet_wrap(~ Factor, scales = "free_y", ncol = 2, 
             labeller = as_labeller(factor_names, label_wrap_gen(width = 20))) +  # Adjust width as needed  # Adjust ncol as needed
  scale_fill_manual(values = c("red3", "blue3"), labels = c("Negative", "Positive")) +
  labs(
    #title = "Top 5 Variables per Factor by Loading Strength",
    x = "Variable",
    y = "Loading Value",
    fill = "Direction"
  ) +
  theme_minimal(base_size = 24) +
  theme(
    axis.text.y = element_text(size = 24),
    strip.text = element_text(size = 28,face = "bold"),
    legend.position = "bottom"
  ) 
plot(Loads)
ggsave("Loads_20251108_13_top4.pdf", Loads, width = 20, height = 20, units = "in")


print(fa_result$STATISTIC) # Lower = better
fa_result$RMSEA
print(fa_result$TLI)  # Tucker-Lewis Index (>0.95 ideal)
print(fa_result$CFI)  # Comparative Fit Index (>0.95 ideal)

# Plot heatmap (only show significant loadings, e.g., > |0.4|)
ggplot(loadings_melted[abs(loadings_melted$Loading) >= 0.4, ], 
       aes(x = Factor, y = Variable, fill = Loading)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", 
                       midpoint = 0, limits = c(-1, 1)) +
  theme_minimal() +
  labs(title = "Factor Loadings (|Loading| ≥ 0.4)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Print variables with strong loadings (|>0.4|) per factor
print(fa_result$loadings[, 1:10], cutoff = 0.4, sort = TRUE)



factor_scores <- fa_result$scores  # From your factor analysis
fwrite(factor_scores, paste0("factor_scores_", format(Sys.Date(), "%Y%m%d"), ".csv"))

