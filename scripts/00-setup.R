
############################################################
# PROJECT: IRT Linking and True-Score Equating
# SCRIPT: 00_setup.R
# PURPOSE: Establish project environment, paths, and settings
# AUTHOR: Joseph R. Vilches
############################################################


#-----------------------------------------------------------
# 1. PROJECT DIRECTORY
#-----------------------------------------------------------

# The working directory should be the root of the RStudio
# project (the folder containing the .Rproj file).

project_root <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

cat("Project directory:", project_root, "\n")


#-----------------------------------------------------------
# 2. DEFINE PROJECT PATHS
#-----------------------------------------------------------

project_paths <- list(
  
  root = project_root,
  
  data = file.path(project_root, "data"),
  
  scripts = file.path(project_root, "scripts"),
  
  outputs = file.path(project_root, "outputs"),
  
  output_data = file.path(project_root, "outputs", "data"),
  
  calibration = file.path(project_root, "outputs", "calibration"),
  
  linking = file.path(project_root, "outputs", "linking"),
  
  evaluation = file.path(project_root, "outputs", "evaluation"),
  
  equating = file.path(project_root, "outputs", "equating"),
  
  figures = file.path(project_root, "outputs", "figures"),
  
  report = file.path(project_root, "report")
)


#-----------------------------------------------------------
# 3. CREATE PROJECT DIRECTORIES
#-----------------------------------------------------------

# Create directories if they do not already exist.

directories_to_create <- project_paths[names(project_paths) != "root"]

invisible(
  lapply(
    directories_to_create,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )
)

cat("Project directories checked.\n")


#-----------------------------------------------------------
# 4. REQUIRED PACKAGES
#-----------------------------------------------------------

# Packages required for the analytical workflow and reporting.

required_packages <- c(
  "tidyverse",
  "mirt",
  "equateIRT",
  "knitr",
  "rmarkdown",
  "kableExtra"
)

# Identify packages that are not installed.

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

# Stop execution if required packages are missing.

if (length(missing_packages) > 0) {
  
  cat(
    "\nThe following packages are not installed:\n",
    paste(missing_packages, collapse = ", "),
    "\n"
  )
  
  stop(
    "Install the missing packages before continuing."
  )
  
} else {
  
  cat("All required packages are installed.\n")
  
}


#-----------------------------------------------------------
# 5. LOAD PACKAGES
#-----------------------------------------------------------

library(tidyverse)
library(mirt)
library(equateIRT)
library(knitr)
library(rmarkdown)
library(kableExtra)


#-----------------------------------------------------------
# 6. REPRODUCIBILITY SETTINGS
#-----------------------------------------------------------

# Establish a reproducible random-number seed.

set.seed(555666)

# Use consistent numeric formatting.

options(
  digits = 4,
  scipen = 999
)


#-----------------------------------------------------------
# 7. VERIFY INPUT DATA FILES
#-----------------------------------------------------------

expected_data_files <- c(
  "test1.csv",
  "test2.csv"
)

data_file_paths <- file.path(
  project_paths$data,
  expected_data_files
)

missing_data_files <- expected_data_files[
  !file.exists(data_file_paths)
]

if (length(missing_data_files) > 0) {
  
  warning(
    "The following expected data files were not found: ",
    paste(missing_data_files, collapse = ", ")
  )
  
} else {
  
  cat("Both assessment datasets were located.\n")
  
}


#-----------------------------------------------------------
# 8. PROJECT CONFIGURATION SUMMARY
#-----------------------------------------------------------

cat("\n")
cat("============================================\n")
cat("IRT LINKING PROJECT: SETUP COMPLETE\n")
cat("============================================\n")

cat("Project root:", project_paths$root, "\n")

cat("Data directory:", project_paths$data, "\n")

cat("Output directory:", project_paths$outputs, "\n")

cat("Required packages:", length(required_packages), "\n")

cat("Random seed: 555666\n")

cat("============================================\n")


#-----------------------------------------------------------
# END OF SCRIPT
#-----------------------------------------------------------
