
setwd("~/SDSU/Graduate Program & Thesis stuff/Chap 1 Stuff/Big Datasets")

install.packages("readxl")
library(readxl)
library(dplyr)
install.packages("corrplot")
library(corrplot)
install.packages("pheatmap")
library(pheatmap)
install.packages("openxlsx")
library(openxlsx)



#Input dataset (MAKE SURE ALL NUMERIC PREDICTORS ACTUALLY ARE NUMERIC IN EXCEL)
dataset <- read_excel("~/SDSU/Graduate Program & Thesis stuff/Chap 1 Stuff/Big Datasets/BRT Predictors V3.xlsx")
View(dataset)
str (dataset)



#correlation 
result <- cor(dataset, use = "pairwise.complete.obs") #NAs exist in the data so "pairwise.complete.obs" is needed
result

# Define colors for correlations
col <- colorRampPalette(c("blue", "white", "red"))(200)


# Plot with corrplot
corrplot(result, method = "color", col = col,  
         type = "upper",   # show only upper triangle
         tl.col = "black", # text label color
         tl.srt = 45,      # text label rotation
         addCoef.col = "black", # show correlation values
         number.cex = 0.7,
         # Highlight only correlations >0.7 or <-0.7
         diag = FALSE,
         is.corr = TRUE)


# Create a workbook and worksheet
wb <- createWorkbook()
addWorksheet(wb, "Correlations")


# Write the correlation matrix
writeData(wb, "Correlations", round(result, 3), startCol = 1, startRow = 1, rowNames = TRUE)

# Define a style for strong correlations
strongPos <- createStyle(fontColour = "#9C0006", bgFill = "#FFC7CE") # red-ish for >0.7
strongNeg <- createStyle(fontColour = "#0000FF", bgFill = "#DCE6F1") # blue-ish for =<0.7


# Get number of rows and columns
n <- nrow(result)
m <- ncol(result)


# Apply conditional formatting
for (i in 1:n) {
  for (j in 1:m) {
    val <- result[i,j]
    if (!is.na(val)) {
      if (val > 0.7) {
        addStyle(wb, "Correlations", strongPos, rows = i+1, cols = j+1, gridExpand = TRUE)
      } else if (val < -0.7) {
        addStyle(wb, "Correlations", strongNeg, rows = i+1, cols = j+1, gridExpand = TRUE)
      }
    }
  }
}


saveWorkbook(wb, "Highlighted correlation V2.xlsx", overwrite = TRUE)
