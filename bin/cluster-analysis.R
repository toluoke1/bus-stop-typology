library(readr)
library(readxl)
library(data.table)
library(dplyr)
library(ggplot2)
library(tidyverse)
library(factoextra)
library(cluster)
library(mclust)
library(dplyr)
library(ggplot2)
library(RColorBrewer)
library(viridis)

library(mclust)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DescTools)   # for descriptive statistics and visualization
library(ggplot2)
library(lvplot)
library(GGally)

library(factoextra)
library(cluster)

rm (list =ls())

############################################################

setwd("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/3. Cluster Analysis")

factor_scores <- read_csv("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/2. Factor Analysis/factor_scores_20250910.csv")
cleaned_data <- read_csv("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/1. Data Processing/cleaneddata_20250818.csv")
bus_stops_with_ranks <- read_csv("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/1. Data Processing/bus_stops_with_result_with_ranks2_20251008.csv")

# Standardize the factor scores (important for distance-based clustering)
scaled_factors <- scale(factor_scores)

# 2. Determine Optimal Clusters
set.seed(777)  # For reproducibility
# Covariance model types in mclust
model_types <- c("EII", "VII", "EEI", "VEI", "EVI", "VVI",
                 "EEE", "EEV", "VEV", "VVV")
#model_types <- c("VVV")
results_list <- list()

# Outer loop over number of clusters
for (g in 1:20) {
  for (model in model_types) {
    fit <- Mclust(scaled_factors, G = g, modelNames = model)
    
    logLik_val <- fit$loglik
    n_params <- length(fit$parameters$mean) + length(fit$parameters$variance$sigma)
    aic_val <- 2 * n_params - 2 * logLik_val
    bic_val <- fit$bic
    
    results_list[[paste0(model, "_", g)]] <- data.frame(
      Model = model,
      Clusters = g,
      LogLikelihood = logLik_val,
      AIC = aic_val,
      BIC = bic_val
    )
  }
}

# Combine results
results_df <- bind_rows(results_list)


# Long format for plotting
results_long <- results_df %>%
  pivot_longer(cols = c("AIC", "BIC", "LogLikelihood"),
               names_to = "Metric",
               values_to = "Value")

fwrite(results_long, paste0("GMMclustersgridsearch", format(Sys.Date(), "%Y%m%d"), ".csv"))

results_long <- read_csv("GMMclustersgridsearch20251031.csv")


# Best G for each model/metric
best_points <- results_long %>%
  group_by(Model, Metric) %>%
  {
    bind_rows(
      filter(., Metric == "LogLikelihood") %>% slice_max(Value, n = 1, with_ties = FALSE),
      filter(., Metric == "BIC") %>% slice_max(Value, n = 1, with_ties = FALSE),
      filter(., Metric == "AIC") %>% slice_min(Value, n = 1, with_ties = FALSE)
    )
  } %>%
  ungroup()

# Mark overall best across ALL models
overall_best <- best_points %>%
  group_by(Metric) %>%
  {
    bind_rows(
      filter(., Metric == "LogLikelihood") %>% slice_max(Value, n = 1, with_ties = FALSE),
      filter(., Metric == "BIC") %>% slice_max(Value, n = 1, with_ties = FALSE),
      filter(., Metric == "AIC") %>% slice_min(Value, n = 1, with_ties = FALSE)
    )
  } %>%
  ungroup()

best_points <- best_points %>%
  mutate(OverallBest = paste(Model, Clusters, Metric) %in%
           paste(overall_best$Model, overall_best$Clusters, overall_best$Metric))
results_long <- results_long %>%
  mutate(mod = Model)
  #mutate(mod = "Full Covariance")
# # Plot with best points marked
# ggplot(results_long, aes(x = Clusters, y = Value, color = Model)) +
#   geom_line() +
#   geom_point() +
#   coord_cartesian(xlim = c(1, 30)) +
#   geom_point(data = best_points,
#              aes(x = Clusters, y = Value),
#              color = "black", size = 3, shape = 8, stroke = 1) +
#   facet_wrap(~Metric, scales = "free_y", ncol = 1) +
#   theme_minimal(base_size = 14) +
#   labs(title = "Model Fit Metrics Across G and Covariance Models",
#        subtitle = "Black stars = Best G for each model/metric",
#        x = "Number of Clusters (G)",
#        y = "Metric Value")


GMM_Models <- ggplot(results_long, aes(x = Clusters, y = Value, color = mod)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(limits = c(1, 20), breaks = 1:20) +
  facet_wrap(~ Metric, scales = "free_y", ncol = 1) +
  geom_vline(xintercept = 13, linetype = "dashed", color = "red") + # Added vertical line
    # geom_point(data = best_points, shape = 21, fill = "white", size = 3, stroke = 1.2) +
  # geom_point(data = filter(best_points, OverallBest),
  #            shape = 21, fill = "gold", size = 4, stroke = 1.5) +
  theme_minimal(base_size = 24) +
  theme(legend.position = "bottom")+
  labs(#title = "GMM Model Selection (G = 1–20)",
    #subtitle = "White = Best per Model | Gold = Overall Best",
    y = "",
    color = "Covariance Specification")

plot(GMM_Models)


library(stringr)

# Optional: recode metric names to full versions
results_long <- results_long %>%
  mutate(Metric = recode(Metric,
                         "AIC" = "Akaike Information Criterion",
                         "BIC" = "Bayesian Information Criterion",
                         "Log Likelihood" = "Log-Likelihood"))

# Wrap long facet labels at a sensible width (e.g., 18 characters)
results_long <- results_long %>%
  mutate(Metric = str_wrap(Metric, width = 15))

GMM_Models <- ggplot(results_long, aes(x = Clusters, y = Value, color = mod)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.0) +
  geom_vline(xintercept = 13, linetype = "dashed", color = "red", linewidth = 0.8) +
  scale_x_continuous(limits = c(1, 20), breaks = 1:20) +
  #scale_color_viridis_d(option = "D", end = 0.85, name = "Covariance\nSpecification") +
  
  # Facet with wrapped vertical labels
  facet_wrap(~ Metric, scales = "free_y", ncol = 1, strip.position = "left") +
  
  theme_minimal(base_size = 24) +
  theme(
    legend.position = "bottom",
    strip.placement = "outside",
    strip.text.y.left = element_text(
      angle = 90,              # vertical orientation
      hjust = 0.5,
      vjust = 0.5,
      face = "bold",
      size = 20,
      lineheight = 0.9         # tighten vertical spacing for multi-line labels
    ),
    panel.spacing = unit(0.6, "lines"),
    axis.title.y = element_blank(),
    panel.border = element_rect(colour = "grey80", fill = NA, linewidth = 0.4)
  ) +
  labs(
    x = "Number of Clusters (K)",
    color = "Covariance Specification"
  )

plot(GMM_Models)


ggsave("GMM_Models_20251110.pdf", GMM_Models, width = 14.3, height = 15, units = "in")
#------------------------------------------------------------------------------------------------------
#set.seed(234)  # For reproducibility
#set.seed(777)  # For reproducibility
set.seed(235)  # For reproducibility

sil_results <- data.frame(G = integer(), Avg_Sil_Width = numeric())

# Loop through G = 2 to 12
for (g in 2:20) {
  model <- Mclust(scaled_factors, G = g, modelNames = "VVV")  # full covariance
  
  # Compute silhouette
  sil <- silhouette(model$classification, dist(scaled_factors))
  
  # Store average silhouette width
  sil_results <- rbind(
    sil_results,
    data.frame(G = g, Avg_Sil_Width = mean(sil[, 3]))
  )
}

fwrite(sil_results, paste0("sil_results", format(Sys.Date(), "%Y%m%d"), ".csv"))

sil_results <- read_csv("sil_results20251031.csv")


# Plot average silhouette width per G
GMM_Sil <- ggplot(sil_results, aes(x = G, y = Avg_Sil_Width)) +
  geom_line(color = "blue") +  # All lines black
  geom_point(color = "blue", size = 2) + # All points black
  scale_x_continuous(limits = c(1, 20), breaks = 1:20) +
  geom_vline(xintercept = sil_results$G[which.max(sil_results$Avg_Sil_Width)],
             linetype = "dashed", color = "red") +
  labs(
    #title = "Average Silhouette Width for GMM (Model = VVV)",
    x = "Number of Clusters (K)",
    y = "Average Silhouette Score"
  ) +
  theme_minimal(base_size = 24)

plot(GMM_Sil)
ggsave("GMM_Sil_20251110.pdf", GMM_Sil, width = 14.3, height = 8.6, units = "in")
#------------------------------------------------------------------------------------------------------
library(ggplot2)
library(gridExtra)


# Create plot1 (unchanged)
plot1 <- ggplot(sil_results, aes(x = G, y = Avg_Sil_Width)) +
  geom_line() +
  geom_point(size = 2) +
  scale_x_continuous(limits = c(1, 20), breaks = 1:20) +
  geom_vline(xintercept = sil_results$G[which.max(sil_results$Avg_Sil_Width)],
             linetype = "dashed", color = "red") +
  labs(
    x = "Number of Clusters (G)",
    y = "Average Silhouette Width"
  ) +
  theme_minimal()

# Create plot2 with black lines/points and x-intercept at 13
plot2 <- ggplot(results_long, aes(x = Clusters, y = Value, group = mod)) +
  geom_line(color = "black") +  # All lines black
  geom_point(color = "black") + # All points black
  scale_x_continuous(limits = c(1, 20), breaks = 1:20) +
  geom_vline(xintercept = 13, linetype = "dashed", color = "red") + # Added vertical line
  facet_wrap(~ Metric, scales = "free_y", ncol = 1) +
  theme_minimal(base_size = 20) +
  theme(legend.position = "none") + # Removed legend since all are black
  labs(y = "Metric Value")

plot3 <- grid.arrange(plot2, plot1, ncol = 1)
plot(plot3)
ggsave("GMM_Model_Sil_20181029.pdf", plot3, width = 14.3, height = 8.6, units = "in")


#------------------------------------------------------------------------------------------------------
set.seed(777)  # For reproducibility
# Fit GMM with best parameters
best_gmm <- Mclust(scaled_factors, G = 13, modelNames = "VVV", verbose = FALSE)

# Convert factor scores to dataframe if they're in list format
factor_scores_df <- as.data.frame(factor_scores)

# Add cluster assignments to dataframe
factor_scores_df <- factor_scores_df %>%
  mutate(Cluster = factor(best_gmm$classification))#%>%
#mutate(annual_crash_rate  = cleaned_data$crash_rate_raw)
fwrite(factor_scores_df, paste0("factor_scores_df_", format(Sys.Date(), "%Y%m%d"), ".csv"))



#------------------------------------------------------------------------------------------------------
# ✅ 3. Determine Optimal Number of Clusters (Elbow + Silhouette)
# Elbow method
# Function to compute total within-cluster sum of squares

# 1. Compute WSS more robustly
wss <- function(k) {
  suppressWarnings({  # Suppress Quick-TRANSfer warning
    kmeans_result <- kmeans(scaled_factors, centers = k, nstart = 25, iter.max = 50)
  })
  kmeans_result$tot.withinss
}

# 2. Calculate WSS values
k_values <- 1:15
wss_values <- sapply(k_values, wss)

# 3. Find elbow point (2nd derivative method)
second_deriv <- diff(diff(wss_values))
elbow_point <- which.min(second_deriv) + 1  # Add 1 because diff reduces length

sample_index <- sample(nrow(scaled_factors), 10000)
#fviz_nbclust(scaled_factors[sample_index, ], kmeans, method = "wss") +

# Create and save the plot
elbow_plot <- fviz_nbclust(scaled_factors, kmeans, method = "wss", k.max = 15) +
  geom_vline(xintercept = elbow_point, linetype = 2, color = "red") +
  #labs(title = "Elbow Method for Optimal k",
  #     subtitle = paste("Suggested clusters:", elbow_point)) +
  theme(text = element_text(size = 20),
        axis.text = element_text(size = 20),
        axis.title = element_text(size = 20),
        plot.title = element_text(size = 20),
        plot.subtitle = element_text(size = 20))

elbow_plot
# Save the plot
ggsave("kmeans_elbow_plot.png", elbow_plot, width = 14.3, height = 8.6, units = "in")

# Silhouette method

# Function to compute average silhouette width
# Silhouette analysis with proper distance matrix
sil_analysis <- function(k) {
  d <- dist(scaled_factors)
  km <- kmeans(scaled_factors, centers = k, nstart = 25)
  ss <- silhouette(km$cluster, d)
  mean(ss[, 3])
}

sil_values <- sapply(2:15, sil_analysis)  # k starts at 2 for silhouette

optimal_k_sil <- which.max(sil_values) + 1  # Add 1 since we started at k=2

fviz_nbclust(scaled_factors, kmeans, method = "silhouette") +
  geom_vline(xintercept = optimal_k_sil, linetype = 2, color = "blue") +
  labs(title = "Silhouette Analysis",
       subtitle = paste("Optimal clusters:", optimal_k_sil))


#------------------------------------------------------------------------------------------------------

#Radar Plot:

library(fmsb)
# 2. Radar Plot of Cluster Centroids
# Calculate cluster centroids
centroids <- aggregate(. ~ Cluster, 
                       data = factor_scores_df, 
                       FUN = mean)
# Pivot longer for ggplot
centroids_long <- centroids %>%
  pivot_longer(-Cluster, names_to = "Factor", values_to = "Score")

# Map variable names to descriptive labels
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

centroids_long$Factor <- factor_names[centroids_long$Factor]

cluster_names <- c(
  "1" = "Low Traffic Residentials",
  "2" = "High Flow Corridors",
  "3" = "High Variability Links",
  "4" = "Major Connector Hubs",
  "5" = "Narrow Local Roads",
  "6" = "Neighborhood Connectors",
  "7" = "Moderately Narrow Roads",
  "8" = "Well Maintained Routes",
  "9" = "Pedestrian Friendly Zones",
  "10" = "Public Transit Hubs",
  "11" = "Highway Intersections",
  "12" = "Dense Urban Core",
  "13" = "Mixed Use Corridors"
)

# Keep cluster labels separate
clusters <- centroids$Cluster
centroids <- centroids[ , !(names(centroids) %in% "Cluster")]

# fmsb requires a "max-min row" on top of the data
# Define global max and min across all centroids
max_vals <- apply(centroids, 2, max)
min_vals <- apply(centroids, 2, min)

# Add these rows to the dataframe
centroids_scaled <- rbind(max_vals, min_vals, centroids)
rownames(centroids_scaled) <- c("Max", "Min", paste0("Cluster_", clusters))


# Set base R plotting parameters
op <- par(cex.lab = 1.8, cex.axis = 1.8, cex.main = 1.8)  # Increase axis and title font sizes
png("ClusterProfiles_201251003.png", width = 800, height = 600)

### ---- Combined Radar Plot ----
radarchart(centroids_scaled,
           pcol = rainbow(ncol(radar_data)),
           pfcol = scales::alpha(rainbow(length(clusters)), 0.3),
           plwd = 2,
           plty = 1,
           cglcol = "grey",
           cglty = 1,
           cglwd = 0.8,
           vlcex = 0.8,
           title = "Cluster Profiles (Factor Score Averages)")

legend("topright", legend = paste0("Cluster ", clusters),
       col = rainbow(length(clusters)), lty = 1, lwd = 2, bty = "n")

dev.off()
par(op)

### ---- Individual Radar Plots ----
# One plot per cluster
#par(mfrow = c(ceiling(length(clusters)/2), 2)) # adjust layout
par(mfrow = c(ceiling(length(clusters)/2), 2),
    mar = c(1, 1, 2, 1))  # bottom, left, top, right margins

for (i in seq_along(clusters)) {
  dat <- rbind(max_vals, min_vals, centroids[i, , drop = FALSE])
  rownames(dat) <- c("Max", "Min", paste0("Cluster_", clusters[i]))
  png(filename = paste0("ClusterProfiles_", clusters[i], "_radar_20180827.png"), width = 800, height = 800)
  
  radarchart(dat,
             axistype = 1,
             pcol = "blue", pfcol = scales::alpha("blue", 0.3), plwd = 2,
             cglcol = "grey", cglty = 1, axislabcol = "grey20", cglwd = 0.8,
             vlcex = 0.8,
             title = paste("Cluster", clusters[i]))
}
par(mfrow = c(1,1))  # reset
dev.off()

#----------------------------------------------------------------------


library(ggplot2)
library(dplyr)
# 1. Boxplot of Factor Scores by Cluster
# 

# Convert to long format for plotting
factor_long <- pivot_longer(factor_scores_df, 
                            cols = -Cluster,
                            names_to = "Factor",
                            values_to = "Score")


# Apply both factor and cluster labels
factor_long <- factor_long %>%
  mutate(
    Factor = factor_names[Factor],
    Cluster = factor(cluster_names[as.character(Cluster)], 
                     levels = cluster_names)
  )


# Calculate cluster signatures (mean factor scores)
cluster_signatures <- factor_long %>%
  group_by(Cluster, Factor) %>%
  summarise(Mean_Score = mean(Score))
fwrite(cluster_signatures, paste0("cluster_signatures_", format(Sys.Date(), "%Y%m%d"), ".csv"))

# Create custom color palette for clusters
n_clusters <- length(unique(factor_long$Cluster))

cluster_colors <- colorRampPalette(brewer.pal(8, "Set2"))(n_clusters)

# https://medialab.github.io/iwanthue/
cluster_colors <- c(
  "#87d899",
  "#b94bd1",
  "#ffac35",
  "#7080ff",
  "#dc7300",
  "#00a2e2",
  "#a53500",
  "#3adbd5",
  "#ff6971",
  "#006930",
  "#ff9fdb",
  "#495925",
  "#ddc47d"
)

FactorClusters <- ggplot(factor_long, aes(x = Cluster, y = Score, fill = Cluster)) +
  geom_boxplot(alpha = 0.7) +
  facet_wrap(~Factor, 
             ncol = 3,  # Adjust based on your 12 factors
             scales = "free_y") +
  scale_fill_manual(values = cluster_colors) +   # use your custom colors
  #scale_fill_brewer(palette = "Set3") +
  labs(#title = "Cluster Comparisons Across Factors",
       #subtitle = "Each factor scales independently",
       x = "Cluster Types",
       y = "Score",
       fill = "Types") +
  theme_minimal(base_size = 24) +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, size = 24),
    axis.text.y = element_text(size = 24),
    strip.text = element_text(size = 28,face = "bold"),
    legend.position = "none" # <-- removes legend
  ) 
plot(FactorClusters)
#ggsave("FactorClusters_13_20250910.pdf", FactorClusters, width = 18, height = 20, units = "in")
ggsave(paste0("FactorClusters_13_", format(Sys.Date(), "%Y%m%d"), ".pdf"), FactorClusters, width = 18, height = 30, units = "in")
ggsave(paste0("FactorClusters_13_", format(Sys.Date(), "%Y%m%d"), ".png"), FactorClusters, width = 30, height = 18, units = "in")



ClusterFactors <- ggplot(factor_long, aes(x = Score, y = as.factor(Factor), fill = Cluster)) +
  geom_boxplot()+
  facet_wrap(~Cluster, 
             ncol = 4,  # Adjust based on your 12 factors
             scales = "free_x",
             labeller = labeller(Cluster = label_wrap_gen(10))) +  # Add text wrapping
  scale_fill_manual(values = cluster_colors) +   # use your custom colors
  labs(#title = "Cluster Comparisons Across Factors",
    x = "Cluster Types",
    y = "Factor Score",     
    fill = "Types") +
  theme_minimal(base_size = 24) +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, size = 24),
    axis.text.y = element_text(size = 24),
    strip.text = element_text(size = 28,face = "bold"),
    legend.position = "none" # <-- removes legend
  ) 
plot(ClusterFactors)
ggsave(paste0("ClusterFactors_13_", format(Sys.Date(), "%Y%m%d"), ".png"), ClusterFactors, width = 18, height = 30, units = "in")
ggsave(paste0("FactorClusters_13_4col", format(Sys.Date(), "%Y%m%d"), ".png"), ClusterFactors, width = 30, height = 18, units = "in")




lettervalue <- ggplot(factor_long, aes(x = as.factor(Factor), y = Score, fill = Cluster)) +
  geom_lv(alpha = 0.7) +
  geom_boxplot(outlier.alpha = 0, coef=0, fill="#00000000")+
  facet_wrap(~Cluster, 
             ncol = 3,  # Adjust based on your 12 factors
             scales = "free_y") +
  scale_fill_manual(values = cluster_colors) +   # use your custom colors
  #scale_fill_viridis_d() +  # Use viridis discrete palette for fill
  #scale_fill_brewer(palette = "Set3") +
  labs(#title = "Cluster Comparisons Across Factors",
       x = "Types",
       y = "Factor Score",     
       fill = "Types") +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
plot(lettervalue)
ggsave("Lettervalue_13_20180827.pdf", lettervalue, width = 14.3, height = 8.6, units = "in")

#------------------------------------------------------------------------------------------------------
#Plot of cluster and annual crash rate

# Convert Cluster to factor for proper categorical treatment
#factor_scores_df$Cluster <- as.factor(factor_scores_df$Cluster)
factor_scores_df$Cluster <- factor(factor_scores_df$Cluster, 
                                   levels = names(cluster_names),
                                   labels = cluster_names)
factor_scores_df <- factor_scores_df %>%
  mutate(annual_crash_rate  = cleaned_data$crash_rate_raw)

crashclusterplot <- ggplot(factor_scores_df, aes(x = Cluster, y = annual_crash_rate, fill = Cluster)) +
  geom_boxplot(alpha = 0.7) +
  labs(#title = "Annual Crash Rate by Cluster",
    x = "Cluster Types", 
    y = "Annual Crash Rate") +
  theme_minimal(base_size = 20) +
  scale_fill_manual(values = cluster_colors) +   # use your custom colors
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels  # Remove legend since x-axis shows clusters
plot(crashclusterplot)
ggsave(paste0("crashclusterplot_", format(Sys.Date(), "%Y%m%d"), ".pdf"), crashclusterplot, width = 18, height = 15, units = "in")



# Create log-transformed crash rate
# Handle zeros by adding small constant before log transformation (if needed)
factor_scores_df$log_crash_rate <- log(factor_scores_df$annual_crash_rate + 0.001)

ggplot(factor_scores_df, aes(x = Cluster, y = log_crash_rate, fill = Cluster)) +
  geom_boxplot(alpha = 0.7) +
  #geom_violin(alpha = 0.7) +
  #geom_boxplot(width = 0.1, fill = "white", alpha = 0.7) +
  labs(title = "Log Annual Crash Rate by Cluster",
       x = "Cluster", 
       y = "Log(Annual Crash Rate + 0.001)") +
  theme_minimal() +
  scale_fill_manual(values = cluster_colors) +   # use your custom colors
  theme(legend.position = "none")


# Check for zeros and handle appropriately
zeros_present <- any(factor_scores_df$annual_crash_rate == 0, na.rm = TRUE)

if (zeros_present) {
  factor_scores_df$log_crash_rate <- log1p(factor_scores_df$annual_crash_rate)  # log(1 + x)
  y_label <- "Log(1 + Annual Crash Rate)"
} else {
  factor_scores_df$log_crash_rate <- log(factor_scores_df$annual_crash_rate)
  y_label <- "Log(Annual Crash Rate)"
}

ggplot(factor_scores_df, aes(x = Cluster, y = log_crash_rate, fill = Cluster)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Log Annual Crash Rate by Cluster",
       x = "Cluster", 
       y = y_label) +
  theme_minimal() +
  scale_fill_viridis_d() +
  theme(legend.position = "none")

# Calculate mean crash rates by cluster
cluster_means <- factor_scores_df %>%
  group_by(Cluster) %>%
  summarise(mean_crash_rate = mean(annual_crash_rate, na.rm = TRUE),
            median_crash_rate = median(annual_crash_rate),
            sd_crash_rate = sd(annual_crash_rate),
            n = n())
fwrite(cluster_means, paste0("cluster_means_", format(Sys.Date(), "%Y%m%d"), ".csv"))


# Create mean plot with wrapped cluster names
Meancrashclusterplot <- ggplot(cluster_means, aes(x = Cluster, y = mean_crash_rate, fill = Cluster)) +
  geom_col(alpha = 1.0) +
  geom_text(aes(label = round(mean_crash_rate, 2)), vjust = -0.5, size = 8) +
  labs(x = "Cluster Types", 
       y = "Mean Annual Crash Rate") +
  theme_minimal(base_size = 20) +
  scale_fill_manual(values = cluster_colors) +   # use your custom colors
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 20),
        axis.text.y = element_text(hjust = 0.5)) +  # Center y-axis labels on ticks
  scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = 30))  # Wrap long names
plot(Meancrashclusterplot)
ggsave(paste0("Meancrashclusterplot_", format(Sys.Date(), "%Y%m%d"), ".pdf"), Meancrashclusterplot, width = 18, height = 15, units = "in")



Meancrashclusterplot <- ggplot(cluster_means, aes(x = Cluster, 
                                                  y = mean_crash_rate, 
                                                  fill = Cluster)) +
  geom_col(alpha = 1.0, width = 0.9) +
  geom_text(aes(label = round(mean_crash_rate, 2)), 
            hjust = -0.2, size = 6, color = "black") +
  coord_flip() +
  labs(x = "Cluster Types", 
       y = "Average Annual Crash Rate") +
  theme_minimal(base_size = 20) +
  scale_fill_manual(values = cluster_colors) +
  scale_x_discrete(limits = rev) +  # This flips the order - last cluster on top
  theme(legend.position = "none",
        axis.text.y = element_text(size = 20, color = "black"),  # Reduced right margin to move labels closer
        axis.text.x = element_text(size = 20, color = "black"),
        plot.title = element_text(hjust = 0.5, size = 20, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank()) +
  expand_limits(y = max(cluster_means$mean_crash_rate) * 1.1)

plot(Meancrashclusterplot)

Meancrashclusterplot2 <- ggplot(
  cluster_means,
  aes(
    x = reorder(Cluster, -mean_crash_rate),  # increasing order
    y = mean_crash_rate,
    fill = Cluster
  )
) +
  geom_col(alpha = 1.0, width = 0.9) +
  geom_text(
    aes(label = round(mean_crash_rate, 2)),
    hjust = -0.2, size = 6, color = "black"
  ) +
  coord_flip() +
  labs(
    x = "Cluster Types",
    y = "Average Annual Crash Rate"
  ) +
  theme_minimal(base_size = 20) +
  scale_fill_manual(values = cluster_colors) +
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 20, color = "black"),
    axis.text.x = element_text(size = 20, color = "black"),
    plot.title = element_text(hjust = 0.5, size = 20, face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank()
  ) +
  expand_limits(y = max(cluster_means$mean_crash_rate) * 1.1)
plot(Meancrashclusterplot2)
ggsave(paste0("Meancrashclusterplot_desc_", format(Sys.Date(), "%Y%m%d"), ".png"), Meancrashclusterplot2, width = 18, height = 15, units = "in")

library(plotly)

cluster_bar <- plot_ly(cluster_means, 
                       x = ~mean_crash_rate, 
                       y = ~Cluster,
                       type = 'bar',
                       orientation = 'h',
                       marker = list(color = cluster_colors,
                                     line = list(color = 'rgba(0,0,0,0.1)', 
                                                 width = 1.2)),
                       text = ~round(mean_crash_rate, 2),
                       textposition = 'outside',
                       textfont = list(size = 24, weight = 'bold'),
                       hoverinfo = 'text',
                       hovertext = ~paste(Cluster, 
                                          "<br>Mean Crash Rate:", 
                                          round(mean_crash_rate, 2))) %>%
  layout(
    xaxis = list(
      title = list(
        text = "Average Annual Crash Rate",
        font = list(size = 24, weight = 'bold'),
        standoff = 20
      ),
      tickfont = list(size = 24, weight = 'bold'),
      range = c(0, max(cluster_means$mean_crash_rate) * 1.1)  # Added x-axis limit expansion
    ),
    yaxis = list(
      title = list(
        text = "Cluster Types",
        font = list(size = 24, weight = 'bold'),
        standoff = 20
      ),
      tickfont = list(size = 24, weight = 'bold'),
      categoryorder = "array",           # Use custom array order
      categoryarray = rev(cluster_means$Cluster)  # Reverse the order
    ),
    showlegend = FALSE,
    margin = list(l = 200, r = 60, t = 80, b = 80)
  )

cluster_bar

# ggplot(cluster_means, aes(x = Cluster, y = mean_crash_rate, fill = Cluster)) +
#   geom_col(alpha = 0.7) +
#   geom_text(aes(label = round(mean_crash_rate, 2)), vjust = -0.5) +
#   labs(#title = "Mean Annual Crash Rate by Cluster",
#        x = "Cluster", 
#        y = "Mean Annual Crash Rate") +
#   theme_minimal(base_size = 20) +
#   #scale_fill_viridis_d() +
#   scale_fill_manual(values = cluster_colors) +   # use your custom colors
#   theme(legend.position = "none")

library(ggridges)

ggplot(factor_scores_df, aes(x = annual_crash_rate, y = Cluster, fill = Cluster)) +
  geom_density_ridges(alpha = 0.7) +
  labs(title = "Density Distribution of Crash Rates by Cluster",
       x = "Annual Crash Rate", 
       y = "Cluster") +
  theme_minimal() +
  scale_fill_viridis_d() +
  theme(legend.position = "none")
#------------------------------------------------------------------------------------------------------

#----------------------------------------------------------------------
# 1. Cluster Profile Statistics Table
library(kableExtra)

# profile_summary <- factor_scores_df %>%
#   group_by(Cluster) %>%
#   summarise(across(everything(), 
#                    list(mean = mean, sd = sd, median = median, n = n()), 
#                    .names = "{.col}_{.fn}")) %>%
#   t() %>%  # Transpose for better readability
#   as.data.frame() %>%
#   rownames_to_column("Metric")

profile_summary <- factor_scores_df %>%
  group_by(Cluster) %>%
  summarise(
    across(everything(), list(mean = mean, sd = sd, median = median), .names = "{.col}_{.fn}"),
    n = n(),   # handle sample size outside `across`
    .groups = "drop"
  ) %>%
  t() %>%  # transpose for readability
  as.data.frame() %>%
  rownames_to_column("Metric")
fwrite(profile_summary, paste0("profile_summary_", format(Sys.Date(), "%Y%m%d"), ".csv"))

# Print as formatted table
kable(profile_summary, digits = 2) %>%
  kable_styling("striped", full_width = FALSE) %>%
  add_header_above(c(" " = 1, "Cluster" = n_clusters)) %>%
  scroll_box(height = "400px")

# Profile Table:
# Focus on factors with highest mean/median values per cluster
# Note clusters with high variability (large SD)

# Heatmap:
# Red = factors significantly above cluster average
# Blue = factors significantly below


# 2. Heatmap of Cluster Characteristics

# if (!require("BiocManager", quietly = TRUE))
#   install.packages("BiocManager")
# BiocManager::install("ComplexHeatmap")
library(ComplexHeatmap)

# Prepare mean factor scores per cluster
heatmap_data <- factor_scores_df %>%
  group_by(Cluster) %>%
  summarise(across(everything(), mean)) %>%
  column_to_rownames("Cluster") %>%
  as.matrix()

# Create annotated heatmap
Heatmap(heatmap_data,
        name = "Mean Score",
        col = circlize::colorRamp2(c(-2, 0, 2), c("blue", "white", "red")),
        row_title = "Cluster",
        column_title = "Factors",
        show_row_names = TRUE,
        cluster_rows = FALSE,
        cluster_columns = FALSE,
        rect_gp = gpar(col = "white", lwd = 1),
        cell_fun = function(j, i, x, y, width, height, fill) {
          grid.text(sprintf("%.1f", heatmap_data[i, j]), x, y, 
                    gp = gpar(fontsize = 10))
        })

# 3. Radar Chart with Statistics

library(fmsb)

# Prepare data with confidence intervals
radar_stats <- factor_scores_df %>%
  group_by(Cluster) %>%
  summarise(across(everything(), 
                   list(mean = mean, 
                        lower = ~mean(.x) - sd(.x), 
                        upper = ~mean(.x) + sd(.x)))) %>%
  pivot_longer(-Cluster, 
               names_to = c("Factor", ".value"), 
               names_sep = "_")

# Plot one cluster's profile with variability
plot_cluster_profile <- function(cluster_num) {
  cluster_data <- radar_stats %>% 
    filter(Cluster == cluster_num) %>%
    select(Factor, mean, lower, upper)
  
  ggplot(cluster_data, aes(x = Factor)) +
    geom_linerange(aes(ymin = lower, ymax = upper), 
                   color = "gray50", linewidth = 1) +
    geom_point(aes(y = mean), color = "red", size = 3) +
    coord_polar() +
    labs(title = paste("Cluster", cluster_num, "Profile with Variability"),
         y = "Score") +
    theme_minimal() +
    theme(axis.text.x = element_text(size = 8))
}

# Example for Cluster 1
plot_cluster_profile(5)

# Radar Charts:
# Wider gray ranges indicate more variable factors
# Outer points = cluster's strongest characteristics

#------------------------------------------------------------------------------------------------------

library(MAP)
library(usmap) 
library(maps) 

library(ggplot2) 

# Add cluster labels to data

datawcluster <- cleaned_data
datawcluster <- datawcluster %>%
  mutate(cluster = factor(best_gmm$classification))

datawcluster <- datawcluster %>%
  mutate(
    crash_rate_walk = (crash_rate_raw / walk_p) * 100,
    crash_rate_pub = (crash_rate_raw / pub_p) * 100,
    crash_rate_aadt_walk =  crash_rate_raw / (walk_p*AADT_new) * (1000000/365)^2,
    crash_rate_aadt_pub =  crash_rate_raw / (pub_p*AADT_new) * (1000000/365)^2
  )

datawcluster <- datawcluster %>%
  mutate(
    crash_rate_aadt = ifelse(crash_rate_aadt >200 , 200, crash_rate_aadt))


namechange <- read_csv("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/Field Names.csv")

names(datawcluster)
rename_map <- setNames(namechange$NewName, namechange$OldName)
names(datawcluster) <- ifelse(names(datawcluster) %in% names(rename_map),
                               rename_map[names(datawcluster)],
                               names(datawcluster))

datawcluster
as.data.frame(datawcluster) 

names(datawcluster)
Desc(datawcluster$cluster)  # check out descriptive stats and visuals to better understand the outcome
fwrite(datawcluster, paste0("datawcluster_", format(Sys.Date(), "%Y%m%d"), ".csv"))


bus_stops_with_ranks <- bus_stops_with_ranks %>%
  mutate(cluster = factor(best_gmm$classification))
fwrite(bus_stops_with_ranks, paste0("bus_stops_with_ranks_cluster_", format(Sys.Date(), "%Y%m%d"), ".csv"))


library(ggplot2)
library(dplyr)

# Count clusters and compute percentage
cluster_counts <- datawcluster %>%
  count(cluster) %>%
  mutate(
    ClusterName = cluster_names[as.character(cluster)],  # Map descriptive names
    pct = n / sum(n) * 100,
    label = paste0(round(pct, 0), "% (n=", n, ")")
  ) %>%
  arrange(cluster)
fwrite(cluster_counts, paste0("cluster_counts_", format(Sys.Date(), "%Y%m%d"), ".csv"))


# Compute total count for the center label
total_n <- sum(cluster_counts$n)

# Pie chart with custom colors and percentages + counts
ggplot(cluster_counts, aes(x = "", y = n, fill = factor(cluster))) +
  geom_bar(stat = "identity", width = 1, color = "black") +
  coord_polar("y", start = 0) +
  geom_text(aes(label = label),
            position = position_stack(vjust = 0.9),  # Increase vjust to move text outward
            color = "black", 
            size = 4.5) +
  scale_fill_manual(values = cluster_colors) +
  labs(title = "Cluster Distribution", fill = "Cluster") +
  theme_void() +
  theme_minimal(base_size = 20) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 20, face = "bold"),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 20)
  )

library(plotly)

# Create the plotly pie chart
clusterpie <- plot_ly(cluster_counts, 
        labels = ~ClusterName, 
        values = ~n, 
        type = 'pie',
        textposition = 'outside',
        textinfo = 'label+percent',
        hoverinfo = 'label+percent+value',
        insidetextfont = list(size = 20, color = 'black'),
        outsidetextfont = list(size = 20, color = 'black'),
        marker = list(colors = cluster_colors,
                      line = list(color = '#FFFFFF', width = 2)),
        hole = 0.5) %>%  # Set hole > 0 for donut chart if preferred
  layout(
    # title = list(
    #   #text = "Cluster Distribution",
    #   font = list(size = 20, weight = 'bold'),
    #   x = 0.5,
    #   xanchor = 'center'
    # ),
    showlegend = FALSE,
    legend = list(
      font = list(size = 20),
      title = list(text = "Cluster", font = list(size = 20))
    ),
    uniformtext = list(
      minsize = 20,    # Minimum font size
      mode = 'hide'    # Hide text if doesn't fit
    )
  )
clusterpie

#Create the donut chart (names only as labels)
clusterpie2 <- plot_ly(
  cluster_counts,
  labels = ~ClusterName,
  values = ~n,
  type = 'pie',
  hole = 0.5,
  text = ~ClusterName,        # only show names
  textposition = 'outside',
  textinfo = 'text+percent',           # suppress percentages in text
  hoverinfo = 'label+percent+value',
  outsidetextfont = list(size = 24, color = 'black', weight = 'bold'),
  marker = list(
    colors = cluster_colors,
    line = list(color = '#FFFFFF', width = 2)
  ),
  pull = 0 #0.02
) %>%
  layout(
    showlegend = FALSE,
    margin = list(l = 50, r = 50, t = 50, b = 58),
    uniformtext = list(minsize = 24, mode = 'show')#,
    # annotations = list(
    #   #text = paste0("n = ", total_n),
    #   x = 0.5,
    #   y = 0.5,
    #   font = list(size = 22, color = 'black'),
    #   showarrow = TRUE
    # )
  )

clusterpie2

htmlwidgets::saveWidget(
  clusterpie2, 
  file = paste0("clusterpie2_", format(Sys.Date(), "%Y%m%d"), ".html")
)

library(fastDummies)

datawcluster_dumm <- datawcluster

datawcluster_dumm <- fastDummies::dummy_cols(
  datawcluster_dumm,
  remove_first_dummy = FALSE,
  remove_selected_columns = TRUE  # Removes original non-numeric column
)

summary(datawcluster)
summary(datawcluster_dumm)

#write.csv(datawcluster, "data_w_cluster_20250813.csv", row.names = TRUE)  
fwrite(datawcluster_dumm, paste0("datawclusterDumm_", format(Sys.Date(), "%Y%m%d"), ".csv"))



datawcluster <- datawcluster %>%
  filter(lat > 0) 

#names(datawcluster)
#dfma_col <- datawcluster[c("V2","V3","V1")] 

ma_map <- map_data("state", region ="massachusetts") 

MAssclust <- ggplot() +
  geom_polygon(data = ma_map, aes(x =long, y = lat, group = group), fill =
                 "transparent", color = "black") +
  geom_point(data = datawcluster, aes(x = lon, y = lat, color = cluster), size = 0.25) +
  scale_color_manual(values = cluster_colors) +   # use your custom colors
  #scale_color_viridis_d(option = "G") +
  #labs( title = "MA Bus Stops Clustered", color = "Cluster" ) +
  theme_minimal(base_size = 20) 
  
plot(MAssclust)
ggsave("MAMapwclust_20250910.pdf", MAssclust, width = 18, height = 15, units = "in")

#------------------------------------------------------------------------------------------------------

cols_to_drop5 <- c("crash", "fid",  "crashKA" , "crash_countKA", "lat", "lon", "stop_lat","stop_lon","crash_count", "crash_rate_aadt", 
                   "crash_rate_vmt",  "crash_rate_per_trip", "crash_rate_aadt_btrip",
                   "crash_rate_pop", "crash_rate_popden", "rank_crashvol")#"crash_rate_raw","crash_count",
datawcluster2 <- datawcluster[, setdiff(names(datawcluster), cols_to_drop5), with = FALSE]

#------------------------------------------------------------------------------------------------------


# Examine cluster characteristics
cluster_profiles <- datawcluster %>%
  group_by(cluster) %>%
  summarise(across(where(is.numeric), mean)) #%>%
#select(-fid)

print(cluster_profiles)
summary(datawcluster)
# Visualize differences between clusters
# For a subset of key variables
KeyVars<- datawcluster %>%
  # select(cluster, total_routes, daily_route_frequency , pub_p, nearestgroc_dist_ft, walk_p, AADT_new, PopDensity, 
  #        Bus.Stop.Total.Crosswalk.Polygons, grocSchoolLibrwithin_2000ft,  bapl_p,
  #        crash_rate_raw ) %>%  #SignalizedWithin250
  select(cluster, 'Dist To Signal Meters', 'Bus Stop Crosswalks' , 'Num Lanes', 'Road Width ft', 'Right of way width', 'BG Area Sqft', 'Pct Commute Walk', 'Pct Commute Bike', 'Pct Commute Transit', 
         'Pct Less Than HS', 'Pop Density', 'Dist To Nearest Grocery ft', grocs_within_2000ft, AADT, 'Dist To Nearest Library ft', 'Count Groc Schools Libr within 2000ft',
         'Annual Crash Rate' ) %>%  #SignalizedWithin250
  pivot_longer(-cluster) %>%
  ggplot(aes(x = factor(cluster), y = value, fill = factor(cluster))) +
  #geom_lv(alpha = 0.7) +
  geom_boxplot(outlier.alpha = 0, coef=0, fill="#00000000")+
  geom_boxplot() +
  scale_fill_manual(values = cluster_colors) +   # use your custom colors
  #scale_fill_viridis_d() +  # Use viridis discrete palette for fill
  facet_wrap(~name, scales = "free_y") +
  labs(title = "Cluster Profiles", x = "Cluster", y = "Value", fill = "Clusters")

plot(KeyVars)
#ggsave("KeyVars_20250910_13_2.pdf", KeyVars, width = 14.3, height = 8.6, units = "in")
ggsave(paste0("keyvarboxplt_", format(Sys.Date(), "%Y%m%d"), ".pdf"), KeyVars, width = 18, height = 15, units = "in")


KeyVars <- datawcluster %>%
  select(cluster, 'Dist To Signal Meters', 'Bus Stop Crosswalks', 'Num Lanes','Road Width ft', 'Right of way width', 
         'BG Area Sqft', 'Pct Commute Walk', 'Pct Commute Bike', 'Pct Commute Transit',
         'Pct Less Than HS', 'Pop Density', 'Dist To Nearest Grocery ft',
         grocs_within_2000ft, AADT, 'Dist To Nearest Library ft',
         'Count Groc Schools Libr within 2000ft', 'Annual Crash Rate') %>%
  pivot_longer(
    cols = -c(cluster, 'Annual Crash Rate'),
    names_to = "Variable",
    values_to = "Value"
  )

# Scatter plots of each variable vs Annual Crash Rate
keyvarsctr <- ggplot(KeyVars, aes(x = `Annual Crash Rate`, y = Value, color = factor(cluster))) +
  geom_point(alpha = 0.6) +
  #geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, alpha = 0.8) +
  facet_wrap(~Variable, scales = "free_y") +
  scale_color_manual(values = cluster_colors) +
  labs(
    title = "Relationships Between Key Variables and Annual Crash Rate by Cluster",
    x = "Annual Crash Rate",
    y = "Variable Value",
    color = "Cluster"
  ) +
  theme_bw(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold")
  )

plot(keyvarsctr)
ggsave(paste0("keyvarsctr_", format(Sys.Date(), "%Y%m%d"), ".pdf"), keyvarsctr, width = 18, height = 15, units = "in")



KeyVars2 <- datawcluster %>%
  select(cluster, 'Dist To Signal Meters', 'Bus Stop Crosswalks', 
         'Pct Commute Walk', 'Pop Density', 'Dist To Nearest Grocery ft',
         'Count Groc Schools Libr within 2000ft', 'Annual Crash Rate') %>%
  pivot_longer(
    cols = -c(cluster, 'Annual Crash Rate'),
    names_to = "Variable",
    values_to = "Value"
  )
keyvarsctr2 <- ggplot(KeyVars2, aes(x = `Annual Crash Rate`, y = Value)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, alpha = 0.8) +
  facet_wrap(~Variable, scales = "free_y") +
  scale_color_manual(values = cluster_colors) +
  labs(
    title = "Relationships Between Key Variables and Annual Crash Rate by Cluster",
    x = "Annual Crash Rate",
    y = "Variable Value",
    color = "Cluster"
  ) +
  theme_bw(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold")
  )

plot(keyvarsctr2)
ggsave(paste0("keyvarsctr3_", format(Sys.Date(), "%Y%m%d"), ".pdf"), keyvarsctr2, width = 18, height = 15, units = "in")


# library(RColorBrewer)
# set3_colors <- brewer.pal(13, "Set3")  # Get 12 colors from Set3 palette
# paired_colors <- brewer.pal(12, "Paired")  # Get 12 colors from Paired palette
# 
# 
# KeyVarsCrash<- datawcluster %>%
#   select(cluster,  crash_rate_raw, crash_rate_aadt)  %>%
#          #pub_p, walk_p, AADT_new, crash_count, crash_rate_aadt_btrip,
#          #crash_rate_walk, crash_rate_pub, crash_rate_aadt_walk, crash_rate_aadt_pub ) %>%  #SignalizedWithin250
#   pivot_longer(-cluster) %>%
#   ggplot(aes(x = factor(cluster), y = value, fill = factor(cluster))) +
#   #geom_lv(alpha = 0.7) +
#   #geom_boxplot(outlier.alpha = 0, coef=0, fill="#00000000")+
#   #geom_boxplot(outlier.shape = NA) +
#   geom_boxplot() +
#   scale_fill_manual(values = cluster_colors) +   # use your custom colors
#   #scale_fill_viridis_d() +  # Use viridis discrete palette for fill
#   facet_wrap(~name, scales = "free_y") +
#   labs(title = "Cluster Profiles", x = "Cluster", y = "Value") +
#   scale_y_continuous(limits = c(0, NA),
#                      # apply upper limit only when facet == crash_rate_aadt
#                      breaks = function(x) {
#                        if (max(x, na.rm = TRUE) > 100) seq(0, 100, by = 20) else pretty(x)
#                      })
# 
# plot(KeyVarsCrash)
# ggsave("KeyVarsCrash_20180819_13_3.pdf", KeyVarsCrash, width = 14.3, height = 8.6, units = "in")

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

# data_filtered %>%
#   group_by(CrosswalkCrossing) %>%
#   summarise(
#     Mean = mean(CrossingDuration, na.rm = TRUE),
#     Median = median(CrossingDuration, na.rm = TRUE),
#     SD = sd(CrossingDuration, na.rm = TRUE),
#     Count = n()
#   )
# 
# ggplot(data_filtered, aes(x = CrosswalkCrossing, y = CrossingDuration, fill = CrosswalkCrossing)) +
#   geom_violin(trim = FALSE, show.legend = FALSE) +
#   geom_boxplot(width = 0.1, fill = "white", outlier.size = 1) +
#   labs(title = "Crossing Duration by Crosswalk Use",
#        x = "Crosswalk Use", y = "Duration (seconds)") +
#   theme_minimal()

p_all <- datawcluster %>%
  select(cluster, crash_rate_raw) %>%
  pivot_longer(-cluster) %>%
  ggplot(aes(x = factor(cluster), y = value, fill = factor(cluster))) +
  geom_violin(trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white", alpha = 0.6, outlier.size = 0.8) +
  scale_fill_manual(values = cluster_colors) +
  facet_wrap(~name, scales = "free_y") +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Cluster", y = "Crash Rate", fill = "Cluster") +
  theme_minimal()
p_all

# Full plot (free y for both variables)
p_all <- datawcluster %>%
  select(cluster, crash_rate_raw) %>%
  pivot_longer(-cluster) %>%
  ggplot(aes(x = factor(cluster), y = value, fill = factor(cluster))) +
  #geom_violin(trim = FALSE) +
  geom_boxplot() +
  scale_fill_manual(values = cluster_colors) +
  facet_wrap(~name, scales = "free_y") +
  #scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Cluster", y = "Value", fill="Cluster")
p_all
ggsave("CrashrateRaw_clusters_20250917pdf", p_all, width = 14.3, height = 8.6, units = "in")

# Just crash_rate_aadt zoomed in
p_aadt <- datawcluster %>%
  select(cluster, crash_rate_aadt) %>%
  pivot_longer(-cluster) %>%
  ggplot(aes(x = factor(cluster), y = value, fill = factor(cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = cluster_colors) +
  coord_cartesian(ylim = c(0, 20)) +   # zoom in only here
  labs(#title = "Cluster Profiles (AADT limited to 100)", 
       x = "Cluster", y = "Value", fill="Cluster")
ggsave("CrashrateAADT_clusters_20250910_13.pdf", p_aadt, width = 14.3, height = 8.6, units = "in")

# Display side by side or replace the facet version

p_aadt


# Create scatter plots with Color Brewer Set 3 palette
KeyVars_scatter <- datawcluster %>%
  select(cluster, total_routes, daily_route_frequency, pub_p, nearestgroc_dist_ft, 
         walk_p, AADT_new, PopDensity, Bus.Stop.Total.Crosswalk.Polygons, 
         grocSchoolLibrwithin_2000ft, passvehage, bapl_p, crash_rate_raw) %>%
  pivot_longer(cols = -c(cluster, crash_rate_raw), 
               names_to = "variable", 
               values_to = "value") %>%
  ggplot(aes(x = value, y = crash_rate_raw, color = factor(cluster))) +
  geom_point(alpha = 0.6, size = 1.5) +
  #scale_color_brewer(palette = "Paired") +
  #scale_color_manual(values = paired_colors) +
  scale_color_manual(values = cluster_colors) +
  #scale_color_viridis_d() +  # Discrete viridis palette
  facet_wrap(~variable, scales = "free_x") +
  labs(#title = "Scatter Plots: Variables vs Crash Rate by Cluster",
       x = "Variable Value",
       y = "Crash Rate (raw)",
       color = "Cluster") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(KeyVars_scatter)
ggsave("KeyVars_scatter_20180827_13_2.pdf", KeyVars, width = 14.3, height = 8.6, units = "in")

# Create scatter plots for each variable against crash_rate_raw
# With trend lines
# With trend lines and Color Brewer Set 3
KeyVars_scatter_trends <- datawcluster %>%
  select(cluster, total_routes, daily_route_frequency, pub_p,  
         walk_p, AADT_new, PopDensity, Bus.Stop.Total.Crosswalk.Polygons, 
         grocSchoolLibrwithin_2000ft, passvehage, bapl_p, crash_rate_raw) %>%
  pivot_longer(cols = -c(cluster, crash_rate_raw), 
               names_to = "variable", 
               values_to = "value") %>%
  ggplot(aes(x = value, y = crash_rate_raw, color = factor(cluster))) +
  geom_point(alpha = 0.4, size = 1) +
  geom_smooth(method = "loess", se = FALSE, size = 1) +
  #scale_color_brewer(palette = "Set3") +
  #scale_color_viridis_d() +  # Discrete viridis palette
  scale_color_manual(values = cluster_colors) +
  facet_wrap(~variable, scales = "free_x") +
  labs(#title = "Scatter Plots with Trend Lines: Variables vs Crash Rate by Cluster",
       x = "Variable Value",
       y = "Crash Rate (raw)",
       color = "Cluster") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(KeyVars_scatter_trends)
ggsave("KeyVars_scatter_trends_20180827_13_2.pdf", KeyVars, width = 14.3, height = 8.6, units = "in")


# Pair plot for key variables colored by cluster
# ggpairs(datawcluster, 
#         columns = c("daily_route_frequency", "walk_p", "AADT_new"),
#         aes(color = factor(cluster)),
#         lower = list(continuous = "smooth"))

#---------------------------------------------------
# Step 5: Validate Clusters Against Crash Data
#---------------------------------------------------
# Compare crash counts across clusters
datawcluster %>%
  group_by(cluster) %>%
  summarise(mean_crashes_raw = mean(crash_count),
            median_crashes_raw = median(crash_count),
            sd_crashes_raw = sd(crash_count),
            mean_crashes_aadt = mean(crash_rate_aadt),
            median_crashes_aadt = median(crash_rate_aadt),
            sd_crashes = sd(crash_rate_aadt),
            n = n())


library(ggplot2)
library(multcompView)
library(dplyr)


# Statistical test for differences
anova_model <- aov(crash_rate_raw ~ factor(cluster), data = datawcluster)
summary(anova_model)

tukey <- TukeyHSD(anova_model)
tukey
# Extract Tukey results into a data frame
tukey_df <- as.data.frame(tukey$`factor(cluster)`)
tukey_df$comparison <- rownames(tukey_df)

# Create a plot of the Tukey HSD results
plot(tukey, las = 2) # las=2 makes axis labels perpendicular

# Compact Letter Display (CLD) for grouping
tukey_letters <- multcompLetters4(anova_model, tukey)
tukey_letters

# 1. Extract the p-values from the Tukey result
tukey_pvals <- tukey$`factor(cluster)`[, "p adj"]

# 2. Generate the compact letter display
cld <- multcompLetters(tukey_pvals)

# 3. Print the letters for each cluster
print(cld$Letters)



# 
# Your ANOVA output shows that crash rates differ significantly across clusters. Let’s break it down:
#   
#   Df (Degrees of freedom):
#   
#   Between groups (factor(cluster)) = 12 → you have 13 clusters total.
# 
# Residuals = 15,275 (your number of observations minus the number of clusters).
# 
# Sum Sq (Sum of Squares):
#   
#   Between clusters = 52.1
# 
# Within clusters (residuals) = 2016.9
# → Only about 2.5% of the variance (52.1 / (52.1+2016.9)) is explained by clusters.
# 
# Mean Sq:
#   
#   Between clusters = 4.345
# 
# Within clusters = 0.132
# 
# F value = 32.91 → very large, meaning group means are much more different than expected by chance.
# 
# Pr(>F) < 2e-16 → highly significant.
# ✅ Reject the null hypothesis that all clusters have the same crash_rate_raw.
# ✅ At least one cluster mean is different.
# Since ANOVA only tells you there is a difference, you’ll likely want a post-hoc test (e.g., Tukey HSD) to see which clusters differ from each other:

# Post-hoc tests are designed to control the family-wise error rate (the increased chance of a false positive when making multiple comparisons).
# The most common one is the Tukey Honest Significant Differences (HSD) test
# Tukey HSD post-hoc

#   
#   diff = mean difference between clusters (e.g., Cluster 4 – Cluster 1 = +0.085)
# 
# lwr/upr = 95% confidence interval of the difference
# 
# p adj = adjusted p-value (multiple comparisons correction)
# 
# Quick takeaways
# 
# Many comparisons are not significant (p adj close to 1, e.g., 2-1, 3-1, 5-1).
# 
# Several cluster pairs are highly significant (p < 0.001), e.g.:
#   
#   Cluster 4 vs 1 (higher crash rate, p < .001)
# 
# Cluster 7 vs 1 (lower crash rate, p < .001)
# 
# Cluster 13 vs almost every cluster (much higher crash rate, p < .001)
# 
# Cluster 7 vs many clusters (consistently lower crash rates)
# 
# This matches your ANOVA: not all clusters differ, but some (like 7 and 13) stand out strongly.

