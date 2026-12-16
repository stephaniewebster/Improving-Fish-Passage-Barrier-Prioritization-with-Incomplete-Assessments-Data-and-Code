#Boosted Regression Tree Model 

### NOTE: The grid search loop used to find the "best" BRT model parameters is at the very end of this code file

setwd()

#library packages
library(readr)
library(readxl)
library(tidyverse)
library(readxl)
library(gbm)
library(raster)
library(sp)
library(dismo)
library(dplyr)

#################### Load Data ####################
all<-read_xlsx("Non-correlated Predictors V4.xlsx")   
summary(all)                      #Summary statistics for every variable
names(all)
str(all)


#################### Data Preparation ####################
all<-mutate_at(all, vars(STATE_ABBR,HUC8,RoadType,Crossing_Type), as.factor)
all$LB_PASTURE <- as.numeric(all$LB_PASTURE) #--- only needed sometimes for some reason

sum(is.na(all$LB_PASTURE)) #there are 35 NAs in this column 

#replace missing flow estimates with "NA" (Needs to be specific for the velocity column)
all$VE_MA[all$VE_MA == -9998] <- NA       #"-9998" means there is missing data ("NA") in the NHDPlusV2 dataset

sum(all$QE_MA == -9998, na.rm = TRUE) # should return 0
sum(all$VE_MA == -9998, na.rm = TRUE) # should return 0
sum(is.na(all$VE_MA))

#transform to a dataframe
all.run<-as.data.frame(all)
class(all.run)


### Remove NAs
colSums(is.na(all.run))                  #checks how many NA's are in each column
all.run3.complete <- na.omit(all.run)   #removes rows that contain NA's (133 rows removed)
nrow(all.run3.complete) 

#create Binary SARP variable
all.run3.complete$SARPbinary <- ifelse(all.run3.complete$SARP_SCORE >= 0.7, 1, 0)
names(all.run3.complete)
all.run3.complete$SARPbinary

#remove bridges and adequate and no crossing
all.run.no.bridge <- all.run3.complete[!all.run3.complete$Crossing_Type %in% c("Adequate", "Bridge", "No Crossing", "Bridge Adequate", "Removed Crossing", "Other"), ]
table(all.run.no.bridge$Crossing_Type)
all.run.no.bridge$Crossing_Type <-as.factor(all.run.no.bridge$Crossing_Type)

#histograms to check SARP dist
#proportion
hist(all.run.no.bridge$SARP_SCORE,
     breaks = 30,
     main = "Histogram of Response Variable",
     xlab = "Response value",
     col = "gray")

#binary
hist(all.run.no.bridge$SARPbinary,
     breaks = 2,
     main = "Histogram of Response Variable",
     xlab = "Response value",
     col = "gray")



#################### Run BRT Model ####################
best.model <- gbm.step(data=all.run.no.bridge,
                       gbm.x = c(5:39),                                            #do c(3:37) if want to include state abbrv 
                       gbm.y = which(names(all.run.no.bridge) == "SARPbinary"),       #Need to specify that SARPbinary is the response
                       family = "bernoulli",
                       tree.complexity = 5,
                       learning.rate = 0.01,   #"low" learning rate
                       bag.fraction = 0.7,
                       n.folds= 10,
                       max.trees = 10000)

### Check Outputs
out.rel.inf1<-summary(best.model)     
out.rel.inf1

#Separate top 15 variables
top_vars <- out.rel.inf1[1:7, ]

# Plot
ggplot(top_vars, aes(x = reorder(var, rel.inf), y = rel.inf)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 7 Variable Importance (GBM)",
       x = "Variable",
       y = "Relative Influence") +
  theme_minimal()


#################### Partial Dependency Plots ####################
par(mfrow = c(1, 2))
gbm.plot(best.model, n.plots = 2)   #partial dependence plot (shape of plot more important than values on plot)


# Open a big plotting window
windows(width = 10, height = 8)   # Windows


# Plot first feature (top variable)
plot(best.model, i.var = 1, type = "response", main = paste("Partial Dependence:", best.model$var.names[1]))

# Plot second feature in a new window
windows(width = 10, height = 8)
plot(best.model, i.var = 6, type = "response", main = paste("Partial Dependence:", best.model$var.names[6]))


### Get slope of second PDP
# Extract partial dependence data for the 6th predictor
pd <- plot(
  best.model,
  i.var = 6,
  type = "response",
  return.grid = TRUE
)

# Convert to a data frame
pd <- as.data.frame(pd)

# Inspect the output
head(pd)
names(pd)

# Keep only points between 0 and 0.2 m/m
pd_subset <- pd[pd[[1]] >= 0 & pd[[1]] <= 0.2, ]

# Identify predictor and partial dependence values
x <- pd_subset[[1]]
y <- pd_subset[[2]]

# Fit linear regression to the selected range
slope_model <- lm(y ~ x, data = data.frame(x, y))

# View slope, R-squared, and significance
summary(slope_model)

# Extract slope coefficient
slope <- coef(slope_model)["x"]
print(slope)


#################### Convert predicted probabilities to 0/1 ####################

# 1) predicted probabilities
p<- predict(
  best.model,
  newdata = all.run.no.bridge,
  n.trees = best.model$n.trees,
  type = "response"
)

# 2) ROC-based threshold
library(pROC)

roc_obj <- roc(all.run.no.bridge$SARPbinary, p)

thr <- coords(roc_obj, "best", best.method = "youden", ret = "threshold")
thr <- as.numeric(thr[1])


# 3) convert to classes
yhat_01 <- as.integer(p >= thr)


# 4) confusion matrix
confusion.matrix<-table(Predicted = yhat_01, Observed = all.run.no.bridge$SARPbinary)
confusion.matrix

write.csv(confusion.matrix, "confusion.matrix.csv")


#################### Specificity and Sensitivity Analyses ####################
# Extract counts
TP <- confusion.matrix["1","1"]
TN <- confusion.matrix["0","0"]
FP <- confusion.matrix["0","1"]
FN <- confusion.matrix["1","0"]

# Calculate metrics
sensitivity <- TP / (TP + FN)
specificity <- TN / (TN + FP)

cat("Sensitivity =", round(sensitivity, 3), "\n")
cat("Specificity =", round(specificity, 3), "\n")


#################### Predict passability for replacement sites ####################
#Read in MT sites for prediction 
prediction_sites <- read_xlsx("MT Replacement Sites.xlsx")


# Convert factors exactly like training data
new_sites <- mutate_at(prediction_sites, 
                       vars(HUC8, RoadType, Crossing_Type), 
                       as.factor)
new_sites$LB_PASTURE <- as.numeric(new_sites$LB_PASTURE)
str(new_sites)

# Remove bridges etc if needed (same filtering as training)
new_sites <- new_sites[!new_sites$Crossing_Type %in% 
                         c("Adequate", "Bridge", "No Crossing",
                           "Bridge Adequate", "Removed Crossing", "Other"), ]


### Predict passability:
pred_prob <- predict(
  best.model,
  newdata = new_sites,
  n.trees = best.model$n.trees,
  type = "response"
)

#Add probability column back to predicted data frame
new_sites$Predicted_Probability <- pred_prob

#Convert predicted probability to 0/1
new_sites$Predicted_Passability <- as.integer(pred_prob >= thr)

View(new_sites)




######################################################################################################
#################### Tuning loop (takes a while to run, not all model runs work, some NAs with low learning rate)

names(all.run.no.bridge)

all.run.no.bridge <- all.run.no.bridge[, ! names(all.run.no.bridge) %in% c("Row_ID", "SARP_SCORE", "HUC8", "STATE_ABBR" )]



# ---- USER INPUTS ----
dat <- all.run.no.bridge            # your data frame
y_col <- "SARPbinary"               # response column (0/1)
x_cols <- setdiff(names(dat), y_col)

# (Optional but common) drop an unnamed index column if it exists
idx_cols <- grep("^Unnamed|^X$|^X\\.", names(dat), value = TRUE)
if (length(idx_cols) > 0) dat[idx_cols] <- NULL

# Recompute x_cols after dropping columns
x_cols <- setdiff(names(dat), y_col)

# Convert character predictors to factors (gbm.step hates character cols)
dat[] <- lapply(dat, function(z) if (is.character(z)) factor(z) else z)

# Ensure response is numeric 0/1
dat[[y_col]] <- as.numeric(dat[[y_col]])
if (!all(dat[[y_col]] %in% c(0, 1, NA))) stop("Response must be 0/1 (or NA).")

# Drop rows with NA in response or predictors used (recommended for tuning loops)
keep <- complete.cases(dat[, c(y_col, x_cols)])
dat2 <- dat[keep, , drop = FALSE]

# Convert names to column indices required by gbm.step
gbm.y <- which(names(dat2) == y_col)
gbm.x <- which(names(dat2) %in% x_cols)

# ---- TUNING GRID ----
grid <- expand.grid(
  tree.complexity = c(1, 2, 3, 4, 5),
  learning.rate   = c(0.1, 0.05, 0.01, 0.005, 0.001),
  bag.fraction    = c(0.5, 0.6, 0.7, 0.75),
  KEEP.OUT.ATTRS  = FALSE
)
grid

n.folds  <- 10
max.trees <- 10000

# ---- SAFE EXTRACT HELPERS (fixes your 1 vs 0 rows error) ----
get1 <- function(x) {
  if (is.null(x) || length(x) == 0) NA else x[1]
}

get_col <- function(df, candidates) {
  if (is.null(df)) return(NA)
  nm <- intersect(candidates, names(df))
  if (length(nm) == 0) return(NA)
  get1(df[[nm[1]]])
}

# ---- LOOP ----
results <- vector("list", nrow(grid))

for (i in seq_len(nrow(grid))) {
  
  tc  <- grid$tree.complexity[i]
  lr  <- grid$learning.rate[i]
  bag <- grid$bag.fraction[i]
  
  cat("\n--- Fit", i, "of", nrow(grid),
      "| tc =", tc, "lr =", lr, "bag =", bag, "---\n")
  
  fit <- tryCatch(
    dismo::gbm.step(
      data = dat2,
      gbm.x = gbm.x,
      gbm.y = gbm.y,
      family = "bernoulli",
      tree.complexity = tc,
      learning.rate   = lr,
      bag.fraction    = bag,
      n.folds         = n.folds,
      max.trees       = max.trees,
      plot.main       = FALSE,
      verbose         = FALSE
    ),
    error = function(e) e
  )
  
  if (inherits(fit, "error")) {
    results[[i]] <- data.frame(
      tree.complexity = tc,
      learning.rate   = lr,
      bag.fraction    = bag,
      n.trees         = NA_integer_,
      cv_deviance     = NA_real_,
      cv_deviance_se  = NA_real_,
      cv_auc          = NA_real_,
      cv_auc_se       = NA_real_,
      train_auc       = NA_real_,
      error_msg       = fit$message,
      stringsAsFactors = FALSE
    )
    next
  }
  
  # Robustly extract CV + training stats across dismo versions
  cvstat <- fit$cv.statistics
  
  cvd   <- get_col(cvstat, c("deviance", "deviance.mean", "cv.deviance", "cv.deviance.mean"))
  cvdse <- get_col(cvstat, c("deviance.se", "cv.deviance.se", "deviance.stderr"))
  cva   <- get_col(cvstat, c("auc", "auc.mean", "discrimination", "discrimination.mean"))
  cvase <- get_col(cvstat, c("auc.se", "discrimination.se", "auc.stderr"))
  
  train_auc <- NA_real_
  if (!is.null(fit$self.statistics)) {
    train_auc <- get_col(fit$self.statistics, c("auc", "discrimination"))
  }
  
  results[[i]] <- data.frame(
    tree.complexity = tc,
    learning.rate   = lr,
    bag.fraction    = bag,
    n.trees         = get1(fit$n.trees),
    cv_deviance     = cvd,
    cv_deviance_se  = cvdse,
    cv_auc          = cva,
    cv_auc_se       = cvase,
    train_auc       = train_auc,
    error_msg       = NA_character_,
    stringsAsFactors = FALSE
  )
}

# Combine to a single data frame
results_df <- do.call(rbind, results)

# View best by CV AUC (descending)
results_df <- results_df[order(results_df$cv_auc, decreasing = TRUE), ]

write.csv(results_df, "tuning ordered AUC table CAC 2.6.25.csv")



names(best.model)
str(best.model, max.level = 1)
best.model$self.statistics
best.model$cv.statistics












