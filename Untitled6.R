 
system("vm_stat")  # macOS
library(pacman)
p_load(
  here, readr, janitor, dplyr,  fuzzyjoin, readr, readxl, tidyr, ggplot2,sf,
  data.table,reshape2, ggplot2, furrr, arsenal, summarytools,nanair,VIM,lubridate,stringr,forcats,treemapify,zip,arrow,purrr,utils,
  epitools,boot,vroom,codigo,duckplyr,hablar,fastDummies,DT,plotly,ggrepel,scales,lme4,lmerTest,mice,Amelia,micemd,MASS,mgcv,glmmTMB,broom.mixed,performance, scale,
  magnify, tidytext,  
  stargazer
)
# =========================== =========================== =========================== =========================== =========================== ===========================

## My color palette
my_colors <- c(
  "#27AAE1" ,"#FE7501", "#76b5c5", "#063970",
  "#eab676","#581845","#FF5733", "#C70039", "#900C3F"
)


## Load the data from google sheet direct
## 
# Load necessary packages
library(googledrive)
library(R.utils)   # for gunzip()
library(dplyr)     # for bind_rows()

# ---------------------------
# 1. Authenticate with Google Drive
# ---------------------------
drive_auth()  # Opens browser for authentication

# ---------------------------
# 2. Specify the Google Drive folder
# ---------------------------
# You can use the folder's URL or ID.
# Example: folder URL: https://drive.google.com/drive/folders/abc123...
folder_url <- "https://drive.google.com/drive/folders/1T_a1IzucM0L_Vl0QqKPdZ0w8zI_NGEup"
# Or use path: "Burden-of-disease-estimation/Data for analysis HBTAP/gbd"
# drive_find(type = "folder", pattern = "gbd")

# Get folder ID from URL
folder_id <- as_id(folder_url)

# List all files in that folder (recursively)
files <- drive_ls(path = folder_id, recursive = TRUE)
head(files)
# Find the row with the target filename

# target_name <- "Acute Kidney Disease and Kidney Injury.csv"
file_row <- files[files$name == "KHIS aggregate facility sickle cell.csv", ]

if (nrow(file_row) == 0) {
  stop("File not found: ", target_name)
}

# Download and read
temp_file <- tempfile(fileext = ".csv")
drive_download(as_id(file_row$id), path = temp_file, overwrite = TRUE)

# Read the CSV
df_sickle <- read_csv(temp_file, show_col_types = FALSE)

# Clean up temporary file
unlink(temp_file)

# Now you have the data frame: df_acute_kidney
head(df_sickle)\

