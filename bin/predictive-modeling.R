# install.packages("parallelly")
# install.packages("caret", dependencies = TRUE)

library(readr)

library(readxl)
library(data.table)

library(dplyr)
library(ggplot2)
library(tidyverse)

library(ggplot2)
library(reshape2)
library(psych)
library(caret)

library(xgboost)
library(SHAPforxgboost)
library(ggplot2)
library(viridis)

library(dplyr)
library(ggplot2)
library(corrplot)
library(psych)
library(data.table)
library(corrplot)
library(glmnet)
library(dplyr)       # for data wrangling
library(DescTools)   # for descriptive statistics and visualization
library(rpart)       # for decision tree application
library(caret)       # for decision tree application and feature importance plot
library(rpart.plot)  # for plotting decision trees
library(vip)         # for feature importance plot
library(ISLR2)       # for accessing Carseats data
library(rattle)
library(randomForest)
library(caret)




rm (list =ls())

############################################################

setwd("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/4. Predictive Modeling")
cleaned_data <- read_csv("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/1. Data Processing/cleaneddata_20250818.csv")

datawcluster <- read_csv("C:/Users/toke/Dropbox/UMass PhD/Projects/1. Pedestrian Transit Safety/4 Models/Cluster Analysis/3. Cluster Analysis/datawclusterDumm_20251003.csv")
names(datawcluster)

cols_to_drop5 <- c("crash", "fid",  "crashKA" , "crash_countKA", "lat", "lon", "stop_lat","stop_lon",
                   "crash_count", #"crash_rate_aadt", 
                   "crash_rate_vmt",  "crash_rate_per_trip", "crash_rate_aadt_btrip",
                   "crash_rate_pop", "crash_rate_popden", "rank_crashvol", "rank_aadt",
                   "rank_trip", "rank_aadt_trip", "rank_popden", "composite_risk_score",
                   "composite_risk_rank" ,"crash_rate_walk", "crash_rate_pub",  "crash_rate_aadt_walk" ,                                                      
                   "crash_rate_aadt_pub" ,"AADTYear_new", "Shoulder..Estimated.width..0.if.not.drivable.", 
                   "Presence.of.Two.Way.Left.Turn.Lane", "SHLDR_LT_W",
                   "SHLDR_LT_T", "TRK_NETWRK", "TOLL_ROAD", "MHS", "Pd_Sf_Type", "Pd_Fc_Type", "Federal_Functional_Class_Minor.Collector",
                   "Federal_Functional_Class_Principal.Arterial...Other.Freeways.or.Expressways", "Control.of.Nearest.Intersection...41_Stop.Controlled",
                   "Control.of.Nearest.Intersection...41_Uncontrolled", "Lighting_0", "Lighting_Lighting.at.Bus.Stop", "Lighting_Lighting.in.Area..Not.at.Bus.Stop.",
                   "Lighting_No.Lighting", "Lighting_Ornamental.Lighting", "parent_station_0", "parent_station_place_54Inds", "parent_station_place_AcaMus",
                   "parent_station_place_HTC", "parent_station_place_UnSta", "parent_station_place.alfcl", "parent_station_place.andrw", "parent_station_place.aport",
                   "parent_station_place.asmnl", "parent_station_place.bbsta", "parent_station_place.brntn", "parent_station_place.conrd", "parent_station_place.crtst",
                   "parent_station_place.davis", "parent_station_place.ER.0115", "parent_station_place.ER.0168", "parent_station_place.fldcr", "parent_station_place.forhl",
                   "parent_station_place.harsq", "parent_station_place.jaksn", "parent_station_place.jfk", "parent_station_place.kencl", "parent_station_place.matt",
                   "parent_station_place.mlmnl", "parent_station_place.MM.0150", "parent_station_place.mvbcl", "parent_station_place.NB.0120", "parent_station_place.newtn",
                   "parent_station_place.nqncy", "parent_station_place.nubn", "parent_station_place.ogmnl", "parent_station_place.orhte", "parent_station_place.qamnl",
                   "parent_station_place.qnctr", "parent_station_place.river", "parent_station_place.rsmnl", "parent_station_place.rugg", "parent_station_place.sstat",
                   "parent_station_place.welln", "parent_station_place.wimnl", "parent_station_place.wondl", "parent_station_place.wtcst",
                   "Existing.Ped.Warning.Sign_Beacon..HAWK.", "Existing.Ped.Warning.Sign_RRFB", "Existing.Ped.Warning.Sign_Warning.Sign.W11.2",
                   "NearestInterectionGeo_Five.or.More.Legs.and.Not.Circular", "NearestInterectionGeo_K.Intersection",
                   "NearestInterectionGeo_Non.Conventional.Intersection", "NearestInterectionGeo_Other.Circular.Intersection", "NearestInterectionGeo_Roundabout",
                   "NearestInterectionGeo_Y.Intersection", "Nearest.Intersection.Traffic.Control_All.Way.Stop", "Nearest.Intersection.Traffic.Control_Other",
                   "Nearest.Intersection.Traffic.Control_Signalized..W.O.Ped.Signal.", "Nearest.Intersection.Traffic.Control_Yield.Sign", "CLASS_Limited.Access.Highway",
                   "CLASS_Minor.street.or.road_minRI.info_no.street.name", "ADMIN_TYPE_Interstate", "RDTYPE_Limited.Access.Highway",
                   "RDTYPE_Minor.street.or.road_minRI.info_no.street.name", "RDTYPE_Ramp", "RDTYPE_Tunnel", "RDTYPE_Tunnel.Limited.Access.Highway",
                   "ROUTE_DIRE_0", "FACILITY_0", "FACILITY_Bicycle.Pedestrian", "FACILITY_Collector_Distributor", "FACILITY_Doubleback", "FACILITY_Mainline_roadway",
                   "FACILITY_Ramp.NB_EB", "FACILITY_Ramp.SB_WB", "FACILITY_Rotary", "FACILITY_Simple.Ramp...Tunnel", "FACILITY_Simple.Ramp_Channelized.Turning.Lane",
                   "FACILITY_Tunnel", "F_CLASS_Interstate", "URBAN_TYPE_0", "URBAN_TYPE_Rural", "URBAN_TYPE_Small.Urban.Cluster", "F_F_CLASS_0", "F_F_CLASS_Interstate",
                   "F_F_CLASS_Local", "F_F_CLASS_Major.Collector", "F_F_CLASS_Minor.Arterial", "F_F_CLASS_Minor.Collector", "F_F_CLASS_Principle.Arterial_Other",
                   "F_F_CLASS_Principle.Arterial_Other.freeways.or.Expressways", "MED_TYPE_0", "MED_TYPE_Positive.Barrier_rigid", "MED_TYPE_Positive.Barrier_unspecified",
                   "MED_TYPE_Postivie..Barrier_semi.rigid", "MED_TYPE_Raised.Median", "MED_TYPE_Unprotected", "CURB_allcurbs_dividedroadway", "STRUCT_CND_Intolerable",
                   "TERRAIN_0", "TERRAIN_Level.Terrain", "TERRAIN_Mountainous.Terrain", "TERRAIN_Rolling.Terrain")#"Existing.Ped.Warning.Sign_Beacon..HAWK.", "Existing.Ped.Warning.Sign_RRFB", "Existing.Ped.Warning.Sign_Warning.Sign.W11.2",

datawcluster2 <- datawcluster[, setdiff(names(datawcluster), cols_to_drop5), with = FALSE]

cor_matrix <- cor(datawcluster2, use = "pairwise.complete.obs")
# Step 2: Identify highly correlated pairs
high_corr_pairs <- which(abs(cor_matrix) > 0.8, arr.ind = TRUE)

high_corr_pairs <- high_corr_pairs[high_corr_pairs[,1] != high_corr_pairs[,2], ]


# Print highly correlated pairs
print(high_corr_pairs)


# Step 3: Remove one variable from each pair
remove_vars <- c()
for (i in seq_len(nrow(high_corr_pairs))) {
  var1 <- rownames(cor_matrix)[high_corr_pairs[i, 1]]
  var2 <- colnames(cor_matrix)[high_corr_pairs[i, 2]]
  
  # Only remove var2 if neither is already in remove_vars
  if (!(var1 %in% remove_vars) & !(var2 %in% remove_vars)) {
    remove_vars <- c(remove_vars, var2)
  }
}
datawcluster3 <- datawcluster2[, setdiff(names(datawcluster2), remove_vars), with = FALSE]

# Optional: Print removed variables
cat("Removed variables:\n")
print(remove_vars)

names(datawcluster3)
# fwrite(datawcluster3, paste0("datawcluster3_", format(Sys.Date(), "%Y%m%d"), ".csv"))


#split data model
set.seed(123)
# split <- createDataPartition(data$crash_rate_aadt_btrip, p = 0.7, list = FALSE)
split <- createDataPartition(datawcluster3$crash_rate_raw, p = 0.7, list = FALSE)
train1_clust <- datawcluster3[split, ]
test1_clust <- datawcluster3[-split, ]

#train model
rf_model1_clust <- randomForest(crash_rate_raw ~ ., data = train1_clust, ntree = 100, importance = TRUE)
print(rf_model1_clust)
varImpPlot(rf_model1_clust, n.var=min(20, nrow(rf_model1_clust$importance)), font.size = 20 )  
# Set base R plotting parameters
op <- par(cex.lab = 1.8, cex.axis = 1.8, cex.main = 1.8)  # Increase axis and title font sizes

# Then plot
varImpPlot(rf_model1_clust, n.var = min(20, nrow(rf_model1_clust$importance)))

# Reset to original parameters
par(op)

pred_clust <- predict(rf_model1_clust, newdata = train1_clust)
rmse_clust <- sqrt(mean((pred_clust - train1_clust$crash_rate_raw)^2))
print(paste("Cluster RF RMSE:", round(rmse_clust, 3)))

#print(paste("Original variable RF RMSE:", round(rmse_orig, 3)))

# Actual values
y_true_clust <- train1_clust$crash_rate_raw

# Residuals
rss_clust <- sum((y_true_clust - pred_clust)^2)
tss_clust <- sum((y_true_clust - mean(y_true_clust))^2)

# R-squared
r_squared_clust <- 1 - (rss_clust / tss_clust)

# Adjusted R-squared
n_clust <- nrow(train1_clust)
p_clust <- ncol(train1_clust) - 1  # subtract target
adj_r_squared_clust <- 1 - (1 - r_squared_clust) * ((n_clust - 1) / (n_clust - p_clust - 1))

# RMSE
rmse_clust <- sqrt(mean((y_true_clust - pred_clust)^2))

mape <- mean(abs((y_true_clust - pred_clust) / y_true_clust)) * 100
print(paste("MAPE:", mape, "%"))

# Print results
cat("R-squared_clust: ", round(r_squared_clust, 4), "\n")
cat("Adjusted R-squared_clust: ", round(adj_r_squared_clust, 4), "\n")
cat("RMSE_clust: ", round(rmse_clust, 4), "\n")


##################################################################################
library(caret)
library(kernelshap)
library(shapviz)

fit <- train(
  crash_rate_raw ~ ., 
  data = train1_clust, 
  method = "rf", 
  tuneGrid = data.frame(mtry = 2:4),
  trControl = trainControl(method = "oob")
)

# Select rows to explain (only feature columns)
#X_explain <- train1_clust[,-1]

X_explain <- train1_clust[, setdiff(names(train1_clust), "crash_rate_raw")]


# Calculate SHAP values
# take subsample as bg_X if data has >500 rows or so
# s <- kernelshap(fit, X = train1_clust[, -1], bg_X = train1_clust) 
s <- kernelshap(fit, X_explain) 
s
sv <- shapviz(s)
sv_importance(sv, kind = "bee")
sv_dependence(sv, v = colnames(X_explain))

head(s$S)

#####################################

library(dplyr)       # for data wrangling
library(DescTools)   # for descriptive statistics and visualization
library(rpart)       # for decision tree application
library(caret)       # for decision tree application and feature importance plot
library(rpart.plot)  # for plotting decision trees
library(vip)         # for feature importance plot
library(ISLR2)       # for accessing Carseats data
# Regression tree model to predict crashcount 
dt_model1 <- rpart(formula = crash_rate_raw ~ ., data= train1_clust, method= "anova")
rpart.plot(dt_model1)
plotcp(dt_model1)

pruned3 <- rpart(formula = crash_rate_raw ~ .,data= train1_clust, method  = "anova",  control = list(cp = 0.011, xval = 10))
rpart.plot(pruned3)


# Alternative way to visualize pruning and tree size
#install.packages("tree")
library(tree)

dt_model2 <- tree(crash_rate_raw ~ ., train1_clust)
summary(dt_model2)

# cv.tree() function to see whether pruning the tree will improve performance
cv.crashes <- cv.tree(dt_model2)
plot(cv.crashes$size, cv.crashes$dev, type = "b")

#####################################
# https://stackoverflow.com/questions/77025093/how-to-get-shap-values-for-caret-models-in-r
library(caret)
library(xgboost)
library(kernelshap)

# Train the XGBoost model
set.seed(123)
xgb_model <- train(
  crash_rate_raw ~ .,
  data = datawcluster3,
  method = "xgbTree",
  #trControl = trainControl(method = "cv", number = 5), # "cross-validation"
  trControl=trainControl(method="repeatedcv", number=5, repeats=2), 
  #trControl = trainControl(method = "oob"), #out-of-bag"
  tuneGrid = expand.grid(
    nrounds = c(50, 100),
    max_depth = c(3, 6),
    eta = c(0.01, 0.1),
    gamma = 0,
    colsample_bytree = c(0.7, 0.8),
    min_child_weight = c(1, 3),
    subsample = c(0.7, 0.8)
    # nrounds = 100,              # fixed boosting rounds #Number of boosting iterations
    # max_depth = 3:5,            # small range of tree depths #Maximum tree depth
    # eta = c(0.1, 0.3),          # common learning rates #Learning rate
    # gamma = 0,                  # no regularization   #gamma: Minimum loss reduction
    # colsample_bytree = 0.8,     # typical value   #Column subsampling ratio
    # min_child_weight = 1,       # default   #min_child_weight: Minimum sum of instance weight needed in a child
    # subsample = 0.8             # typical value   #Row subsampling ratio
  ),
  verbose = FALSE)

# Extract the xgboost model
final_xgb_model <- xgb_model$finalModel
str(final_xgb_model)


X_data <- as.matrix(datawcluster3[, setdiff(names(datawcluster3), "crash_rate_raw")])

library(SHAPforxgboost)

# Calculate SHAP values
shap_values <- shap.values(xgb_model = final_xgb_model, X_train = X_data)
shap_long <- shap.prep(xgb_model = final_xgb_model,  X_train = X_data)
# shap_long <- shap_values$shap_long

# Summary plot
plot3 <- shap.plot.summary(shap_long)
print(plot3)
ggsave("SHAPPlot_20180819.pdf", plot3, width = 14.3, height = 8.6, units = "in")


# 2. Compute feature importance (mean |SHAP|)
feature_importance <- shap.importance(shap_long)
top_features <- head(feature_importance$variable, 10)

# Keep only top 10
top10_feats <- feature_importance$variable[1:10]
shap_long_top10 <- shap_long[shap_long$variable %in% top10_feats, ]
print(top_features)

# Plot summary for top 10
shap.plot.summary(shap_long_top10, dilute =5)


# Force top 20 features
shap.plot.summary(shap_long) + 
  theme(axis.text.y = element_text(size = 8)) +
  scale_y_discrete(limits = rev(unique(shap_long$variable)[1:20]))


if (!dir.exists("SHAP_Plots")) dir.create("SHAP_Plots")

# 3. Loop over top 10 features and save plots
for (feat in top_features) {
  png(filename = paste0("SHAP_Plots/SHAP_dependence_", feat, ".png"), 
      width = 800, height = 600, res = 120)
  
  p <- shap.plot.dependence(
    shap_long, 
    x = feat,
    color_feature = feat
  )
  print(p)   # <-- important: forces plot to render inside png()
  
  dev.off()
}


library(SHAPforxgboost)
library(ggplot2)
library(dplyr)

# Calculate SHAP values

# Get top 20 features by mean absolute SHAP value
top_20_features <- shap_long %>%
  group_by(variable) %>%
  summarize(mean_abs_shap = mean(abs(value))) %>%
  arrange(desc(mean_abs_shap)) %>%
  head(20) %>%
  pull(variable)

# Filter for top 20 features
shap_top20 <- shap_long %>% 
  filter(variable %in% top_20_features)

# Create violin plot with custom colors
shap_violin <- shap_top20 %>%
  ggplot(aes(x = value, y = reorder(variable, abs(value)), fill = variable)) +
  geom_violin(scale = "width", alpha = 0.8) +
  geom_point(aes(color = rfvalue), alpha = 0.6, size = 0.5, position = position_jitter(width = 0.1)) +
  scale_color_gradient2(low = "blue", mid = "blue", high = "red", 
                        midpoint = median(shap_top20$rfvalue),
                        name = "Feature value") +
  scale_fill_viridis_d(option = "plasma", alpha = 0.3) +
  theme_minimal() +
  labs(x = "SHAP value (impact on model output)",
       y = "Feature",
       title = "SHAP Feature Importance - Top 20 Variables",
       subtitle = "Blue = Low feature values, Red = High feature values") +
  theme(legend.position = "right",
        axis.text.y = element_text(size = 9),
        plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10)) +
  guides(fill = "none")  # Remove fill legend

print(shap_violin)


library(SHAPforxgboost)
library(ggplot2)
library(dplyr)

# 1. Prepare SHAP values
shap_long <- shap.prep(
  xgb_model = final_xgb_model, 
  X_train = as.matrix(datawcluster3[, setdiff(names(datawcluster3), "crash_rate_raw")])
)

# 2. Get top 10 features
feature_importance <- shap.importance(shap_long)
top10_feats <- feature_importance$Feature[1:10]

# 3. Filter SHAP values for top 10
shap_long_top10 <- shap_long %>% 
  filter(variable %in% top10_feats)

# 4. Violin plot with color gradient (low = blue, high = red)
library(ggplot2)
library(dplyr)

ggplot(shap_top20, aes(x = reorder(variable, -abs(value)), 
                            y = value, fill = rfvalue)) +
  geom_violin(scale = "width", trim = TRUE, color = "gray30") +
  geom_jitter(aes(color = rfvalue), size = 0.4, alpha = 0.6) +
  scale_color_gradient(low = "blue", high = "red") +
  scale_fill_gradient(low = "blue", high = "red") +
  coord_flip() +
  labs(
    x = "Feature", 
    y = "SHAP value", 
    title = "SHAP Violin Plots (Top 10 Features)",
    color = "Raw Feature Value", 
    fill = "Raw Feature Value"
  ) +
  theme_minimal(base_size = 14)

ggplot(shap_top20, aes(x = reorder(variable, -abs(value)), y = value)) +
  geom_violin(scale = "width", trim = TRUE, fill = "gray90", color = "gray40") +
  geom_jitter(aes(color = rfvalue), size = 0.5, alpha = 0.6, width = 0.2) +
  scale_color_gradient(low = "blue", high = "red") +
  coord_flip() +
  labs(
    x = "Feature", 
    y = "SHAP value", 
    title = "SHAP Violin Plots (Top 10 Features)",
    color = "Raw Feature Value"
  ) +
  theme_minimal(base_size = 14)
