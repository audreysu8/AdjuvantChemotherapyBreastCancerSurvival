# Biostat 209 Final Project Initial Data Cleaning

# handle imports
library(readr)

# Read in data
tibble <- read_tsv("breastcancerchin2006.tsv")
# Convert tibble to dataframe
df <- as.data.frame(tibble)

# Extract basic information about df
print("column names of df:")
print(colnames(df))

print("dimensions of df:")
print(dim(df))

print("structure of df:")
print(str(df))

print("summary of df:")
print(summary(df))

print("number of missing values per column of df:")
print(colSums(is.na(df)))

print("number of missing values in df:")
print(sum(is.na(df)))

print("number of entries in df:")
print(nrow(df) * ncol(df))

print("percentage of missing values in df:")
print(100 * (sum(is.na(df)) / (nrow(df) * ncol(df))))

print("table for 'disease_binary':")
print(table(df$disease_binary))

print("table for 'chemo':")
print(table(df$chemo))

print("table for 'horm':")
print(table(df$horm))

print("number of patients who did not receive chemotherapy, hormone therapy, or radiation therapy:")
print(nrow(df[!is.na(df$rad) & !is.na(df$horm) & !is.na(df$chemo) & df$rad == 0 & df$horm == 0 & df$chemo == 0, ]))

print("number of patients who do not have Estrogen Receptors or Progesterone Receptors:")
print(nrow(df[!is.na(df$er) & !is.na(df$pr) & df$er == 0 & df$pr == 0, ]))

# Address missing values

# Drop rows with missing "chemo" variable bc shouldn't have missing exposure 
df <- df[!is.na(df$chemo), ]
print("shape of df after removing rows with missing values for 'chemo':")
print(dim(df))

# Drop rows with missing "DSS" bc shouldn't have missing outcome of DSS
df <- df[!is.na(df$DSS), ]
print("shape of df after removing rows with missing values for 'DSS':")
print(dim(df))
# it appears that dropping rows with missing "chemo" variable also removed row with missing DSS

# Drop rows with missing "DSS.time" bc shouldn't have missing survival measure 
df <- df[!is.na(df$DSS.time), ]
print("shape of df after removing rows with missing values for 'DSS.time':")
print(dim(df))
# it appears that dropping rows with missing "chemo" variable also removed row with missing DSS.time

# Impute missing values for 'stage' with mode of non NA values in 'stage'
# NOTE: can't do biological imputation bc values in TNM columns aren't available to do this 
df$stage[is.na(df$stage)] <- as.integer(names(sort(table(df$stage), decreasing = TRUE))[1])

# Impute missing values for 'size' with mean of non NA values in 'size'
df$size[is.na(df$size)] <- mean(df$size, na.rm = TRUE)

# Impute missing values in 'subCor' column by filling them with closest profile using variables 'er', 'pr', 'erb_ihc', 'p53_ihc', and 'ki67'
ki67_cutoff <- 20 # Set ki67 cutoff 

df$subBio <- NA # Set up new "subBio" column corresponding to what the closest tumor subtype profile is based on other variables, initially set all values equal to NA

df$subBio[
  (!df$er %in% "Positive") &
  (!df$pr %in% "Positive") &
  (!df$erb_ihc %in% 1)
] <- "basal"

df$subBio[
  (df$erb_ihc %in% 1) & (!df$er %in% "Positive") & (!df$pr %in% "Positive")
] <- "erbb2"

df$subBio[
  (df$er %in% "Positive" | df$pr %in% "Positive") &
  (!df$erb_ihc %in% 1) &
  (ifelse(is.na(df$ki67), 0, df$ki67) < ki67_cutoff)
] <- "lumA"

df$subBio[
  ((df$er %in% "Positive" | df$pr %in% "Positive") &
  (df$erb_ihc %in% 1 | (!df$erb_ihc %in% 1 & ifelse(is.na(df$ki67), 0, df$ki67) >= ki67_cutoff)))
| (df$p53_ihc %in% 1)
] <- "lumb"

df$subBio[
  is.na(df$subBio)
] <- "norm"

# Now I replace missing values in "subCor" with corresponding value from "subBio"
df$subCor[is.na(df$subCor)] <- df$subBio[is.na(df$subCor)]

# Impute missing values for 'SBR_grade' with mode of non NA values in 'SBR_grade'
df$SBR_grade[is.na(df$SBR_grade)] <- as.integer(names(sort(table(df$SBR_grade), decreasing = TRUE))[1])

# Impute missing values for 'horm' using most logical choice based on whether patient has ER receptors or PR receptors
df$horm[is.na(df$horm) & (df$er == "Negative") & (df$pr == "Negative")] <- 0

# Find whether there are missing values for "age_dx" or not
print("number of missing values for 'age_dx':")
print(sum(is.na(df$age_dx))) # There are no missing values for "age_dx", so no imputation needed

# Mediators of "distrec_binary" and "disease_binary" won't be included in model, so don't need to impute 

# Extract some summary statistics after all missing values addressed
print("number of missing values per column of df:")
print(colSums(is.na(df)))

print("remaining dimensions of df after addressing missing values:")
print(dim(df))

# Create an outcome including competing risks that is coded such that 0 = censored, 1 = died from breast cancer, 2 = death from another cause 
df$DSS_CR <- df$DSS
df$DSS_CR[(df$DSS == 0) & (df$OS == 1)] <- 2

print("number of missing values in 'DSS_CR':")
print(sum(is.na(df$DSS_CR)))

print("dimensions of df after adding 'DSS_CR':")
print(dim(df))

# Extract some summary stats about new df
# Extract basic information about df
print("column names of df:")
print(colnames(df))

print("dimensions of df:")
print(dim(df))

print("structure of df:")
print(str(df))

print("summary of df:")
print(summary(df))

print("number of missing values per column of df:")
print(colSums(is.na(df)))

print("number of missing values in df:")
print(sum(is.na(df)))

print("number of entries in df:")
print(nrow(df) * ncol(df))

print("percentage of missing values in df:")
print(100 * (sum(is.na(df)) / (nrow(df) * ncol(df))))

print("table for 'disease_binary':")
print(table(df$disease_binary))

print("table for 'chemo':")
print(table(df$chemo))

print("table for 'horm':")
print(table(df$horm))

print("table for 'DSS_CR':")
print(table(df$DSS_CR))

print("number of patients who did not receive chemotherapy, hormone therapy, or radiation therapy:")
print(nrow(df[!is.na(df$rad) & !is.na(df$horm) & !is.na(df$chemo) & df$rad == 0 & df$horm == 0 & df$chemo == 0, ]))

print("number of patients who do not have Estrogen Receptors or Progesterone Receptors:")
print(nrow(df[!is.na(df$er) & !is.na(df$pr) & df$er == 0 & df$pr == 0, ]))

# recode subCor variable
df$subCor[df$subCor == "basal"] <- 0
df$subCor[df$subCor == "erbb2"] <- 1
df$subCor[df$subCor == "lumA"] <- 2
df$subCor[df$subCor == "lumb"] <- 3
df$subCor[df$subCor == "norm"] <- 4

# rescale age_dx variable
df$age_dx_10 <- df$age_dx / 10

# save current version of df as csv
write.csv(df, "breastcancer.csv", row.names = FALSE)