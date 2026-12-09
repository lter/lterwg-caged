## --------------------------------------------------------------- ##
# CAGED Setup
## --------------------------------------------------------------- ##

# Purpose:
## Creates all folders needed by any subsequent phase of the workflow

## ------------------------------------------- ##
# Create Local Folders ----
## ------------------------------------------- ##

# Create needed folders
## 'data/' folder and sub-folders
dir.create(path = file.path("data", "raw"), showWarnings = FALSE, recursive = TRUE)
dir.create(path = file.path("data", "diagnostic"), showWarnings = FALSE)

## 'graphs/' folder for exploratory graphs
dir.create(path = file.path("graphs", "model_predictions"), showWarnings = FALSE, recursive = TRUE)

## 'results/' folder for statistical results
dir.create(path = file.path("results"), showWarnings = FALSE)

# End ----
