# Biostat 209 Final Project Summary Characteristics Tables

# handle imports
library(readr)
library(car)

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

# Create an outcome including competing risks that is coded such that 0 = censored, 1 = died from breast cancer, 2 = death from another cause 
df$DSS_CR <- df$DSS
df$DSS_CR[(!is.na(df$DSS)) & (df$DSS == 0) & (!is.na(df$OS)) & (df$OS == 1)] <- 2

print("dimensions of df after adding 'DSS_CR':")
print(dim(df))

# I conduct the calculations for summary statistics Table 1 - stratified by chemo status

# chemo
nchemo <- sum(df$chemo == 1, na.rm = TRUE)
print("number of patients that underwent chemo:")
print(nchemo)

print("percentage of patients that underwent chemo:")
print(round((nchemo / nrow(df)) * 100, 2))

n_nochemo <- sum(df$chemo == 0, na.rm = TRUE)
print("number of patients that did not undergo chemo:")
print(n_nochemo)

print("percentage of patients that did not undergo chemo:")
print(round((n_nochemo / nrow(df)) * 100, 2))

n_nachemo <- sum(is.na(df$chemo), na.rm = TRUE)
print("number of patients with NA values for 'chemo':")
print(n_nachemo)

print("percentage of patients that have NA values for chemo:")
print(round((n_nachemo / nrow(df)) * 100, 2))

print("prop test comparing whether percentage of chemotherapy")
print("among all patients with recorded values statistically significantly differs from 0.5:")
print(prop.test(
  x = sum(df$chemo == 1, na.rm = TRUE),  # number receiving chemo
  n = sum(!is.na(df$chemo)),              # total non-missing
  p = 0.5,                                # expected proportion
  alternative = "two.sided"
))

# stage
nstage1_chemo <- sum(df$stage == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer stage 1 that underwent chemo:")
print(nstage1_chemo)

print("percentage of patients that underwent chemo that have cancer stage 1")
print(round((nstage1_chemo / nchemo) * 100, 2))

nstage2_chemo <- sum(df$stage == 2 & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer stage 2 that underwent chemo:")
print(nstage2_chemo)

print("percentage of patients that underwent chemo that have cancer stage 2")
print(round((nstage2_chemo / nchemo) * 100, 2))

nstage3_chemo <- sum(df$stage == 3 & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer stage 3 that underwent chemo:")
print(nstage3_chemo)

print("percentage of patients that underwent chemo that have cancer stage 3")
print(round((nstage3_chemo / nchemo) * 100, 2))

nstage4_chemo <- sum(df$stage == 4 & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer stage 4 that underwent chemo:")
print(nstage4_chemo)

print("percentage of patients that underwent chemo that have cancer stage 4")
print(round((nstage4_chemo / nchemo) * 100, 2))

nstagena_chemo <- sum(is.na(df$stage) & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer stage NA that underwent chemo:")
print(nstagena_chemo)

print("percentage of patients that underwent chemo that have cancer stage NA")
print(round((nstagena_chemo / nchemo) * 100, 2))

nstage1_no_chemo <- sum(df$stage == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer stage 1 that did not undergo chemo:")
print(nstage1_no_chemo)

print("percentage of patients that did not undergo chemo that have cancer stage 1")
print(round((nstage1_no_chemo / n_nochemo) * 100, 2))

nstage2_no_chemo <- sum(df$stage == 2 & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer stage 2 that did not undergo chemo:")
print(nstage2_no_chemo)

print("percentage of patients that did not undergo chemo that have cancer stage 2")
print(round((nstage2_no_chemo / n_nochemo) * 100, 2))

nstage3_no_chemo <- sum(df$stage == 3 & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer stage 3 that did not undergo chemo:")
print(nstage3_no_chemo)

print("percentage of patients that did not undergo chemo that have cancer stage 3")
print(round((nstage3_no_chemo / n_nochemo) * 100, 2))

nstage4_no_chemo <- sum(df$stage == 4 & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer stage 4 that did not undergo chemo:")
print(nstage4_no_chemo)

print("percentage of patients that did not undergo chemo that have cancer stage 4")
print(round((nstage4_no_chemo / n_nochemo) * 100, 2))

nstagena_no_chemo <- sum(is.na(df$stage) & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer stage NA that did not undergo chemo:")
print(nstagena_no_chemo)

print("percentage of patients that did not undergo chemo that have cancer stage NA")
print(round((nstagena_no_chemo / n_nochemo) * 100, 2))

print("fisher test for whether 'stage' and 'chemo' differ statistically significantly or not")
print(fisher.test(table(df$stage, df$chemo)))
print(chisq.test(table(df$stage, df$chemo))$expected)

#subCor
nbasal_chemo <- sum(df$subCor == "basal" & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer subtype basal that underwent chemo:")
print(nbasal_chemo)

print("percentage of patients that underwent chemo that have cancer subtype 'basal'")
print(round((nbasal_chemo / nchemo) * 100, 2))

nerbb2_chemo <- sum(df$subCor == "erbb2" & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer subtype 'erbb2' that underwent chemo:")
print(nerbb2_chemo)

print("percentage of patients that underwent chemo that have cancer subtype 'erbb2'")
print(round((nerbb2_chemo / nchemo) * 100, 2))

nlumA_chemo <- sum(df$subCor == "lumA" & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer subtype 'lumA' that underwent chemo:")
print(nlumA_chemo)

print("percentage of patients that underwent chemo that have cancer subtype 'lumA'")
print(round((nlumA_chemo / nchemo) * 100, 2))

nlumb_chemo <- sum(df$subCor == "lumb" & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer subtype 'lumb' that underwent chemo:")
print(nlumb_chemo)

print("percentage of patients that underwent chemo that have cancer subtype 'lumb'")
print(round((nlumb_chemo / nchemo) * 100, 2))

nnorm_chemo <- sum(df$subCor == "norm" & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer subtype 'norm' that underwent chemo:")
print(nnorm_chemo)

print("percentage of patients that underwent chemo that have cancer subtype 'norm'")
print(round((nnorm_chemo / nchemo) * 100, 2))

nna_chemo <- sum(is.na(df$subCor) & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer subtype NA that underwent chemo:")
print(nna_chemo)

print("percentage of patients that underwent chemo that have cancer subtype NA")
print(round((nna_chemo / nchemo) * 100, 2))

nbasal_nochemo <- sum(df$subCor == "basal" & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer subtype basal that did not undergo chemo:")
print(nbasal_nochemo)

print("percentage of patients that did not undergo chemo that have cancer subtype 'basal'")
print(round((nbasal_nochemo / n_nochemo) * 100, 2))

nerbb2_nochemo <- sum(df$subCor == "erbb2" & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer subtype 'erbb2' that did not undergo chemo:")
print(nerbb2_nochemo)

print("percentage of patients that did not undergo chemo that have cancer subtype 'erbb2'")
print(round((nerbb2_nochemo / n_nochemo) * 100, 2))

nlumA_nochemo <- sum(df$subCor == "lumA" & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer subtype 'lumA' that did not undergo chemo:")
print(nlumA_nochemo)

print("percentage of patients that did not undergo chemo that have cancer subtype 'lumA'")
print(round((nlumA_nochemo / n_nochemo) * 100, 2))

nlumb_nochemo <- sum(df$subCor == "lumb" & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer subtype 'lumb' that did not undergo chemo:")
print(nlumb_nochemo)

print("percentage of patients that did not undergo chemo that have cancer subtype 'lumb'")
print(round((nlumb_nochemo / n_nochemo) * 100, 2))

nnorm_nochemo <- sum(df$subCor == "norm" & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer subtype 'norm' that did not undergo chemo:")
print(nnorm_nochemo)

print("percentage of patients that did not undergo chemo that have cancer subtype 'norm'")
print(round((nnorm_nochemo / n_nochemo) * 100, 2))

nna_nochemo <- sum(is.na(df$subCor) & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer subtype NA that did not undergo chemo:")
print(nna_nochemo)

print("percentage of patients that did not undergo chemo that have cancer subtype NA")
print(round((nna_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'subCor' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$subCor, df$chemo)))
print(chisq.test(table(df$subCor, df$chemo))$expected)

#SBR_grade
nsbr1_chemo <- sum(df$SBR_grade == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer SBR grade 1 that underwent chemo:")
print(nsbr1_chemo)

print("percentage of patients that underwent chemo that have cancer SBR grade 1")
print(round((nsbr1_chemo / nchemo) * 100, 2))

nsbr2_chemo <- sum(df$SBR_grade == 2 & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer SBR grade 2 that underwent chemo:")
print(nsbr2_chemo)

print("percentage of patients that underwent chemo that have cancer SBR grade 2")
print(round((nsbr2_chemo / nchemo) * 100, 2))

nsbr3_chemo <- sum(df$SBR_grade == 3 & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer SBR grade 3 that underwent chemo:")
print(nsbr3_chemo)

print("percentage of patients that underwent chemo that have cancer SBR grade 3")
print(round((nsbr3_chemo / nchemo) * 100, 2))

nsbrna_chemo <- sum(is.na(df$SBR_grade) & df$chemo == 1, na.rm = TRUE)
print("number of patients with cancer SBR grade NA that underwent chemo:")
print(nsbrna_chemo)

print("percentage of patients that underwent chemo that have cancer SBR grade NA")
print(round((nsbrna_chemo / nchemo) * 100, 2))

nsbr1_nochemo <- sum(df$SBR_grade == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer SBR grade 1 that did not undergo chemo:")
print(nsbr1_nochemo)

print("percentage of patients that did not undergo chemo that have cancer SBR grade 1")
print(round((nsbr1_nochemo / n_nochemo) * 100, 2))

nsbr2_nochemo <- sum(df$SBR_grade == 2 & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer SBR grade 2 that did not undergo chemo:")
print(nsbr2_nochemo)

print("percentage of patients that did not undergo chemo that have cancer SBR grade 2")
print(round((nsbr2_nochemo / n_nochemo) * 100, 2))

nsbr3_nochemo <- sum(df$SBR_grade == 3 & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer SBR grade 3 that did not undergo chemo:")
print(nsbr3_nochemo)

print("percentage of patients that did not undergo chemo that have cancer SBR grade 3")
print(round((nsbr3_nochemo / n_nochemo) * 100, 2))

nsbrna_nochemo <- sum(is.na(df$SBR_grade) & df$chemo == 0, na.rm = TRUE)
print("number of patients with cancer SBR grade NA that did not undergo chemo:")
print(nsbrna_nochemo)

print("percentage of patients that did not undergo chemo that have cancer SBR grade NA")
print(round((nsbrna_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'SBR_grade' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$SBR_grade, df$chemo)))
print(chisq.test(table(df$SBR_grade, df$chemo))$expected)

#rad
nrad1_chemo <- sum(df$rad == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients that underwent radiation that also that underwent chemo:")
print(nrad1_chemo)

print("percentage of patients that underwent chemo that underwent radiation")
print(round((nrad1_chemo / nchemo) * 100, 2))

nrad0_chemo <- sum(df$rad == 0 & df$chemo == 1, na.rm = TRUE)
print("number of patients that did not undergo radiation that also that underwent chemo:")
print(nrad0_chemo)

print("percentage of patients that underwent chemo that did not undergo radiation")
print(round((nrad0_chemo  / nchemo) * 100, 2))

nradna_chemo <- sum(is.na(df$rad) & df$chemo == 1, na.rm = TRUE)
print("number of patients where we don't know about their radiation status but they underwent chemo:")
print(nradna_chemo)

print("percentage of patients that underwent chemo but we don't know about their radiation status")
print(round((nradna_chemo  / nchemo) * 100, 2))

nrad1_nochemo <- sum(df$rad == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients that underwent radiation that did not undergo chemo:")
print(nrad1_nochemo)

print("percentage of patients that did not undergo chemo that underwent radiation")
print(round((nrad1_nochemo / n_nochemo) * 100, 2))

nrad0_nochemo <- sum(df$rad == 0 & df$chemo == 0, na.rm = TRUE)
print("number of patients that did undergo radiation and did not undergo chemo:")
print(nrad0_nochemo)

print("percentage of patients that did not undergo chemo that did not undergo radiation")
print(round((nrad0_nochemo / n_nochemo) * 100, 2))

nradna_nochemo <- sum(is.na(df$rad) & df$chemo == 0, na.rm = TRUE)
print("number of patients where radiation status is unknown and did not undergo chemo:")
print(nradna_nochemo)

print("percentage of patients that did not undergo chemo where radiation status is unknown")
print(round((nradna_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'rad' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$rad, df$chemo)))
print(chisq.test(table(df$rad, df$chemo))$expected)

#horm
nhorm1_chemo <- sum(df$horm == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients that underwent hormone therapy that also that underwent chemo:")
print(nhorm1_chemo)

print("percentage of patients that underwent chemo that underwent hormone therapy")
print(round((nhorm1_chemo / nchemo) * 100, 2))

nhorm0_chemo <- sum(df$horm == 0 & df$chemo == 1, na.rm = TRUE)
print("number of patients that did not undergo hormone therapy and underwent chemo:")
print(nhorm0_chemo)

print("percentage of patients that underwent chemo that did not undergo hormone therapy")
print(round((nhorm0_chemo / nchemo) * 100, 2))

nhormna_chemo <- sum(is.na(df$horm) & df$chemo == 1, na.rm = TRUE)
print("number of patients where we don't know about their hormone therapy status but they underwent chemo:")
print(nhormna_chemo)

print("percentage of patients that underwent chemo but we don't know about their hormone therapy status")
print(round((nhormna_chemo / nchemo) * 100, 2))

nhorm1_nochemo <- sum(df$horm == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients that underwent hormone therapy that also did not undergo chemo:")
print(nhorm1_nochemo)

print("percentage of patients that did not undergo chemo that underwent hormone therapy")
print(round((nhorm1_nochemo / n_nochemo) * 100, 2))

nhorm0_nochemo <- sum(df$horm == 0 & df$chemo == 0, na.rm = TRUE)
print("number of patients that did not undergo hormone therapy and did not undergo chemo:")
print(nhorm0_nochemo)

print("percentage of patients that did not undergo chemo that did not undergo hormone therapy")
print(round((nhorm0_nochemo / n_nochemo) * 100, 2))

nhormna_nochemo <- sum(is.na(df$horm) & df$chemo == 0, na.rm = TRUE)
print("number of patients where we don't know about their hormone therapy status and they did not undergo chemo:")
print(nhormna_nochemo)

print("percentage of patients that did not undergo chemo where we don't know about their hormone therapy status")
print(round((nhormna_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'horm' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$horm, df$chemo)))
print(chisq.test(table(df$horm, df$chemo))$expected)

#family_history
nfamily1_chemo <- sum(df$family_history == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients that have a family history of breast cancer that also underwent chemo:")
print(nfamily1_chemo)

print("percentage of patients that underwent chemo that have a family history of breast cancer")
print(round((nfamily1_chemo / nchemo) * 100, 2))

nfamily0_chemo <- sum(df$family_history == 0 & df$chemo == 1, na.rm = TRUE)
print("number of patients that don't have a family history of breast cancer that also underwent chemo:")
print(nfamily0_chemo)

print("percentage of patients that underwent chemo that don't have a family history of breast cancer")
print(round((nfamily0_chemo / nchemo) * 100, 2))

nfamilyna_chemo <- sum(is.na(df$family_history) & df$chemo == 1, na.rm = TRUE)
print("number of patients where family history of breast cancer is unknown that also underwent chemo:")
print(nfamilyna_chemo)

print("percentage of patients that underwent chemo where family history of breast cancer is unknown")
print(round((nfamilyna_chemo / nchemo) * 100, 2))

nfamily1_nochemo <- sum(df$family_history == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients that have a family history of breast cancer that did not undergo chemo:")
print(nfamily1_nochemo)

print("percentage of patients that did not undergo chemo that have a family history of breast cancer")
print(round((nfamily1_nochemo / n_nochemo) * 100, 2))

nfamily0_nochemo <- sum(df$family_history == 0 & df$chemo == 0, na.rm = TRUE)
print("number of patients that don't have a family history of breast cancer that did not undergo chemo:")
print(nfamily0_nochemo)

print("percentage of patients that did not undergo chemo that don't have a family history of breast cancer")
print(round((nfamily0_nochemo / n_nochemo) * 100, 2))

nfamilyna_nochemo <- sum(is.na(df$family_history) & df$chemo == 0, na.rm = TRUE)
print("number of patients where family history of breast cancer is known that did not undergo chemo:")
print(nfamilyna_nochemo)

print("percentage of patients that did not undergo chemo where family history of breast cancer is unknown")
print(round((nfamilyna_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'family_history' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$family_history, df$chemo)))
print(chisq.test(table(df$family_history, df$chemo))$expected)

# DSS_CR
nDSS_CR1_chemo <- sum(df$DSS_CR == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients that died of breast cancer that also underwent chemo:")
print(nDSS_CR1_chemo)

print("percentage of patients that underwent chemo that died of breast cancer")
print(round((nDSS_CR1_chemo / nchemo) * 100, 2))

nDSS_CR0_chemo <- sum(df$DSS_CR == 0 & df$chemo == 1, na.rm = TRUE)
print("number of patients that were censored that also underwent chemo:")
print(nDSS_CR0_chemo)

print("percentage of patients that underwent chemo that were censored")
print(round((nDSS_CR0_chemo / nchemo) * 100, 2))

nDSS_CR2_chemo <- sum(df$DSS_CR == 2 & df$chemo == 1, na.rm = TRUE)
print("number of patients that died of another cause that also underwent chemo:")
print(nDSS_CR2_chemo)

print("percentage of patients that underwent chemo that died of another cause")
print(round((nDSS_CR2_chemo / nchemo) * 100, 2))

nDSS_CRna_chemo <- sum(is.na(df$DSS_CR) & df$chemo == 1, na.rm = TRUE)
print("number of patients whose end is unknown that also underwent chemo:")
print(nDSS_CRna_chemo)

print("percentage of patients that underwent chemo whose end is unknown")
print(round((nDSS_CRna_chemo / nchemo) * 100, 2))

nDSS_CR1_nochemo <- sum(df$DSS_CR == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients that died of breast cancer that did not undergo chemo:")
print(nDSS_CR1_nochemo)

print("percentage of patients that did not undergo chemo that died of breast cancer")
print(round((nDSS_CR1_nochemo / n_nochemo) * 100, 2))

nDSS_CR2_nochemo <- sum(df$DSS_CR == 2 & df$chemo == 0, na.rm = TRUE)
print("number of patients that died from another cause that did not undergo chemo:")
print(nDSS_CR2_nochemo)

print("percentage of patients that did not undergo chemo that died from another cause")
print(round((nDSS_CR2_nochemo / n_nochemo) * 100, 2))

nDSS_CR0_nochemo <- sum(df$DSS_CR == 0 & df$chemo == 0, na.rm = TRUE)
print("number of patients that got censored that did not undergo chemo:")
print(nDSS_CR0_nochemo)

print("percentage of patients that did not undergo chemo that got censored")
print(round((nDSS_CR0_nochemo / n_nochemo) * 100, 2))

nDSS_CRna_nochemo <- sum(is.na(df$DSS_CR) & df$chemo == 0, na.rm = TRUE)
print("number of patients whose status is unknown that did not undergo chemo:")
print(nDSS_CRna_nochemo)

print("percentage of patients that did not undergo chemo whose status is unknown")
print(round((nDSS_CRna_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'DSS_CR' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$DSS_CR, df$chemo)))
print(chisq.test(table(df$DSS_CR, df$chemo))$expected)

# distrec_binary
ndist1_chemo <- sum(df$distrec_binary == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients that had distant recurrence of cancer that also underwent chemo:")
print(ndist1_chemo)

print("percentage of patients that underwent chemo that had distant recurrence of cancer")
print(round((ndist1_chemo / nchemo) * 100, 2))

ndist0_chemo <- sum(df$distrec_binary == 0 & df$chemo == 1, na.rm = TRUE)
print("number of patients that had  not have distant recurrence of cancer that also underwent chemo:")
print(ndist0_chemo)

print("percentage of patients that underwent chemo that did not have had distant recurrence of cancer")
print(round((ndist0_chemo / nchemo) * 100, 2))

ndistna_chemo <- sum(is.na(df$distrec_binary) & df$chemo == 1, na.rm = TRUE)
print("number of patients where distant recurrence of cancer status is unknown that also underwent chemo:")
print(ndistna_chemo)

print("percentage of patients that underwent chemo where distant recurrence of cancer status is unknown")
print(round((ndistna_chemo / nchemo) * 100, 2))

ndist1_nochemo <- sum(df$distrec_binary == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients that had distant recurrence of cancer that did not undergo chemo:")
print(ndist1_nochemo)

print("percentage of patients that did not undergo chemo that had distant recurrence of cancer")
print(round((ndist1_nochemo / n_nochemo) * 100, 2))

ndist0_nochemo <- sum(df$distrec_binary == 0 & df$chemo == 0, na.rm = TRUE)
print("number of patients that did not have distant recurrence of cancer that did not undergo chemo:")
print(ndist0_nochemo)

print("percentage of patients that did not undergo chemo that did not have distant recurrence of cancer")
print(round((ndist0_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'distrec_binary' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$distrec_binary, df$chemo)))
print(chisq.test(table(df$distrec_binary, df$chemo))$expected)

# disease_binary
ndisease1_chemo <- sum(df$disease_binary == 1 & df$chemo == 1, na.rm = TRUE)
print("number of patients that had recurrence of cancer that also underwent chemo:")
print(ndisease1_chemo)

print("percentage of patients that underwent chemo that had recurrence of cancer")
print(round((ndisease1_chemo / nchemo) * 100, 2))

ndisease0_chemo <- sum(df$disease_binary == 0 & df$chemo == 1, na.rm = TRUE)
print("number of patients that had no recurrence of cancer that also underwent chemo:")
print(ndisease0_chemo)

print("percentage of patients that underwent chemo that had no recurrence of cancer")
print(round((ndisease0_chemo / nchemo) * 100, 2))

ndiseasena_chemo <- sum(is.na(df$disease_binary) & df$chemo == 1, na.rm = TRUE)
print("number of patients where recurrence of cancer is unknown that also underwent chemo:")
print(ndiseasena_chemo)

print("percentage of patients that underwent chemo where recurrence of cancer is unknown")
print(round((ndiseasena_chemo / nchemo) * 100, 2))

ndisease1_nochemo <- sum(df$disease_binary == 1 & df$chemo == 0, na.rm = TRUE)
print("number of patients that had recurrence of cancer that did not undergo underwent chemo:")
print(ndisease1_nochemo)

print("percentage of patients that did not undergo chemo that had recurrence of cancer")
print(round((ndisease1_nochemo / n_nochemo) * 100, 2))

ndisease0_nochemo <- sum(df$disease_binary == 0 & df$chemo == 0, na.rm = TRUE)
print("number of patients that had no recurrence of cancer that did not undergo chemo:")
print(ndisease0_nochemo)

print("percentage of patients that did not undergo chemo that had no recurrence of cancer")
print(round((ndisease0_nochemo / n_nochemo) * 100, 2))

ndiseasena_nochemo <- sum(is.na(df$disease_binary) & df$chemo == 0, na.rm = TRUE)
print("number of patients where recurrence of cancer is unknown that did not undergo chemo:")
print(ndiseasena_nochemo)

print("percentage of patients that did not undergo chemo where recurrence of cancer is unknown")
print(round((ndiseasena_nochemo / n_nochemo) * 100, 2))

print("chi-square test for whether 'disease_binary' and 'chemo' differ statistically significantly or not")
print(chisq.test(table(df$disease_binary, df$chemo)))
print(chisq.test(table(df$disease_binary, df$chemo))$expected)

# size
mean_size_chemo <- mean(df[df$chemo == 1, ]$size, na.rm = TRUE)
print("mean size of breast cancer tumor among patients that underwent chemo:")
print(mean_size_chemo)

sd_size_chemo <- sd(df[df$chemo == 1, ]$size, na.rm = TRUE)
print("SD size of breast cancer tumor among patients that underwent chemo:")
print(sd_size_chemo)

mean_size_nochemo <- mean(df[df$chemo == 0, ]$size, na.rm = TRUE)
print("mean size of breast cancer tumor among patients that did not undergo chemo:")
print(mean_size_nochemo)

sd_size_nochemo <- sd(df[df$chemo == 0, ]$size, na.rm = TRUE)
print("SD size of breast cancer tumor among patients that did not undergo chemo:")
print(sd_size_nochemo)

qqnorm(df[df$chemo == 1, ]$size, main = "Normal Q-Q Plot for Size and Chemotherapy = Yes")
qqline(df[df$chemo == 1, ]$size, col = "red", lwd = 2)

qqnorm(df[df$chemo == 0, ]$size, main = "Normal Q-Q Plot for Size and Chemotherapy = No")
qqline(df[df$chemo == 0, ]$size, col = "red", lwd = 2)
# not normally distributed for the above

leveneTest(size ~ as.factor(chemo), data = df) #equal variances

wilcox.test(
  df[df$chemo == 1, ]$size,
  df[df$chemo == 0, ]$size,
  alternative = "two.sided"
)

# age_dx
mean_age_chemo <- mean(df[df$chemo == 1, ]$age_dx, na.rm = TRUE)
print("mean age among patients that underwent chemo:")
print(mean_age_chemo)

sd_age_chemo <- sd(df[df$chemo == 1, ]$age_dx, na.rm = TRUE)
print("SD age among patients that underwent chemo:")
print(sd_age_chemo)

mean_age_nochemo <- mean(df[df$chemo == 0, ]$age_dx, na.rm = TRUE)
print("mean age among patients that did not undergo chemo:")
print(mean_age_nochemo)

sd_age_nochemo <- sd(df[df$chemo == 0, ]$age_dx, na.rm = TRUE)
print("SD age among patients that did not undergo chemo:")
print(sd_age_nochemo)

qqnorm(df[df$chemo == 1, ]$age_dx, main = "Normal Q-Q Plot for Age and Chemotherapy = Yes")
qqline(df[df$chemo == 1, ]$age_dx, col = "red", lwd = 2)

qqnorm(df[df$chemo == 0, ]$age_dx, main = "Normal Q-Q Plot for Age and Chemotherapy = No")
qqline(df[df$chemo == 0, ]$age_dx, col = "red", lwd = 2)
# approximately normally distributed for the above

leveneTest(age_dx ~ as.factor(chemo), data = df) #unequal variances

t.test(df[df$chemo == 1, ]$age_dx,
       df[df$chemo == 0, ]$age_dx, alternative = "two.sided",
       var.equal = FALSE)

# DSS.time

mean_DSS_time_chemo <- mean(df[df$chemo == 1, ]$DSS.time, na.rm = TRUE)
print("mean DSS.time among patients that underwent chemo:")
print(mean_DSS_time_chemo)

sd_DSS_time_chemo <- sd(df[df$chemo == 1, ]$DSS.time, na.rm = TRUE)
print("SD DSS.time among patients that underwent chemo:")
print(sd_DSS_time_chemo)

mean_DSS_time_nochemo <- mean(df[df$chemo == 0, ]$DSS.time, na.rm = TRUE)
print("mean DSS.time among patients that did not undergo chemo:")
print(mean_DSS_time_nochemo)

sd_DSS_time_nochemo <- sd(df[df$chemo == 0, ]$DSS.time, na.rm = TRUE)
print("SD DSS.time among patients that did not undergo chemo:")
print(sd_DSS_time_nochemo)

qqnorm(df[df$chemo == 1, ]$DSS.time, main = "Normal Q-Q Plot for DSS.Time and Chemotherapy = Yes")
qqline(df[df$chemo == 1, ]$DSS.time, col = "red", lwd = 2)

qqnorm(df[df$chemo == 0, ]$DSS.time, main = "Normal Q-Q Plot for DSS.Time and Chemotherapy = No")
qqline(df[df$chemo == 0, ]$DSS.time, col = "red", lwd = 2)
# approximately normally distributed for the above

leveneTest(DSS.time ~ as.factor(chemo), data = df) #equal variances

t.test(df[df$chemo == 1, ]$DSS.time,
       df[df$chemo == 0, ]$DSS.time, alternative = "two.sided")

# I conduct the calculations for summary statistics Table 2 - stratified by survival

# DSS_CR
nDSS_CR_0 <- sum(df$DSS_CR == 0, na.rm = TRUE)
print("number of patients that got censored")
print(nDSS_CR_0)

print("percentage of patients that got censored:")
print(round((nDSS_CR_0 / nrow(df)) * 100, 2))

nDSS_CR_1 <- sum(df$DSS_CR == 1, na.rm = TRUE)
print("number of patients that died of breast cancer:")
print(nDSS_CR_1)

print("percentage of patients that died of breast cancer:")
print(round((nDSS_CR_1 / nrow(df)) * 100, 2))

nDSS_CR_2 <- sum(df$DSS_CR == 2, na.rm = TRUE)
print("number of patients that died of other causes:")
print(nDSS_CR_2)

print("percentage of patients that died of other causes:")
print(round((nDSS_CR_2 / nrow(df)) * 100, 2))

nDSS_CR_na <- sum(is.na(df$DSS_CR), na.rm = TRUE)
print("number of patients whose death status is unknown:")
print(nDSS_CR_na)

print("percentage of patients whose death status is unknown:")
print(round((nDSS_CR_na / nrow(df)) * 100, 2))

# chemo
nDSS_CR_0_chemo <- sum(df$chemo == 1 & df$DSS_CR == 0, na.rm = TRUE)
print("number of patients who underwent chemotherapy that got censored")
print(nDSS_CR_0_chemo)

print("percentage of patients that got censored who underwent chemotherapy:")
print(round((nDSS_CR_0_chemo / nDSS_CR_0) * 100, 2))

nDSS_CR_0_nochemo <- sum(df$chemo == 0 & df$DSS_CR == 0, na.rm = TRUE)
print("number of patients who did not undergo chemotherapy that got censored")
print(nDSS_CR_0_nochemo)

print("percentage of patients that got censored who did not undergo chemotherapy:")
print(round((nDSS_CR_0_nochemo / nDSS_CR_0) * 100, 2))

nDSS_CR_0_nachemo <- sum(is.na(df$chemo) & df$DSS_CR == 0, na.rm = TRUE)
print("number of patients that got censored whose chemotherapy status is unknown")
print(nDSS_CR_0_nachemo)

print("percentage of patients that got censored whose chemotherapy status is unknown:")
print(round((nDSS_CR_0_nachemo / nDSS_CR_0) * 100, 2))

nDSS_CR_1_chemo <- sum(df$chemo == 1 & df$DSS_CR == 1, na.rm = TRUE)
print("number of patients that died of breast cancer and underwent chemotherapy")
print(nDSS_CR_1_chemo)

print("percentage of patients that got censored who underwent chemotherapy:")
print(round((nDSS_CR_1_chemo / nDSS_CR_1) * 100, 2))

# Frequency table for chemo stratified by DSS_CR
print("Frequency table for chemo stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  Chemotherapy = df$chemo,
  useNA = "ifany"
)

# percentage table for chemo stratified by DSS_CR
print("percentage table for chemo stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  Chemotherapy = df$chemo,
  useNA = "ifany"
), margin = 1)

print("chi-square test for whether 'chemo' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$chemo, df$DSS_CR)))
print(chisq.test(table(df$chemo, df$DSS_CR))$expected)

# stage
print("Frequency table for stage stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  Stage = df$stage,
  useNA = "ifany"
)

print("percentage table for stage stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  Stage = df$stage,
  useNA = "ifany"
), margin = 1)

print("fisher test for whether 'stage' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$stage, df$DSS_CR))$expected) # use Fisher
print(fisher.test(table(df$stage, df$DSS_CR)))

#subCor
print("Frequency table for 'subCor' stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  Subtype = df$subCor,
  useNA = "ifany"
)

print("percentage table for 'subCor' stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  Subtype = df$subCor,
  useNA = "ifany"
), margin = 1)

print("fisher test for whether 'subCor' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$subCor, df$DSS_CR))$expected)
print(fisher.test(table(df$subCor, df$DSS_CR), simulate.p.value = TRUE))

#SBR_grade
print("Frequency table for 'SBR_grade' stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  Grade = df$SBR_grade,
  useNA = "ifany"
)

print("percentage table for 'SBR_grade' stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  Grade = df$SBR_grade,
  useNA = "ifany"
), margin = 1)

print(chisq.test(table(df$SBR_grade, df$DSS_CR))$expected)
print("fisher test for whether 'SBR_grade' and 'DSS_CR' differ statistically significantly or not")
print(fisher.test(table(df$SBR_grade, df$DSS_CR)))

# rad
print("Frequency table for 'rad' stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  Radiation = df$rad,
  useNA = "ifany"
)

print("percentage table for 'rad' stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  Radiation = df$rad,
  useNA = "ifany"
), margin = 1)

print("Chi square test for whether 'rad' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$rad, df$DSS_CR))$expected)
print(chisq.test(table(df$rad, df$DSS_CR)))

# horm
print("Frequency table for 'horm' stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  Hormone = df$horm,
  useNA = "ifany"
)

print("percentage table for 'horm' stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  Hormone = df$horm,
  useNA = "ifany"
), margin = 1)

print("Chi square test for whether 'horm' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$horm, df$DSS_CR))$expected)
print(chisq.test(table(df$horm, df$DSS_CR)))

# family_history
print("Frequency table for 'family_history' stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  FamilyHistory = df$family_history,
  useNA = "ifany"
)

print("percentage table for 'family_history' stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  FamilyHistory = df$family_history,
  useNA = "ifany"
), margin = 1)

print("Chi square test for whether 'family_history' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$family_history, df$DSS_CR))$expected)
print(chisq.test(table(df$family_history, df$DSS_CR)))

# distrec_binary
print("Frequency table for 'distrec_binary' stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  DistantRecurrence = df$distrec_binary,
  useNA = "ifany"
)

print("percentage table for 'distrec_binary' stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  DistantRecurrence = df$distrec_binary,
  useNA = "ifany"
), margin = 1)

print("Chi square test for whether 'distrec_binary' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$distrec_binary, df$DSS_CR))$expected)
print(chisq.test(table(df$distrec_binary, df$DSS_CR)))

# disease_binary
print("Frequency table for 'disease_binary' stratified by DSS_CR:")
table(
  Survival = df$DSS_CR,
  DiseaseBinary = df$disease_binary,
  useNA = "ifany"
)

print("percentage table for 'disease_binary' stratified by DSS_CR")
prop.table(table(
  Survival = df$DSS_CR,
  DiseaseBinary = df$disease_binary,
  useNA = "ifany"
), margin = 1)

print("Chi square test for whether 'disease_binary' and 'DSS_CR' differ statistically significantly or not")
print(chisq.test(table(df$disease_binary, df$DSS_CR))$expected)
print(chisq.test(table(df$disease_binary, df$DSS_CR)))

# size
mean_size_censored <- mean(df[df$DSS_CR == 0, ]$size, na.rm = TRUE)
print("mean size of breast cancer tumor among patients that were censored:")
print(mean_size_censored)

sd_size_censored <- sd(df[df$DSS_CR == 0, ]$size, na.rm = TRUE)
print("SD size of breast cancer tumor among patients that were censored:")
print(sd_size_censored)

mean_size_diedbreast <- mean(df[df$DSS_CR == 1, ]$size, na.rm = TRUE)
print("mean size of breast cancer tumor among patients that died of breast cancer:")
print(mean_size_diedbreast)

sd_size_diedbreast <- sd(df[df$DSS_CR == 1, ]$size, na.rm = TRUE)
print("SD size of breast cancer tumor among patients that died of breast cancer:")
print(sd_size_diedbreast)

mean_size_diedother <- mean(df[df$DSS_CR == 2, ]$size, na.rm = TRUE)
print("mean size of breast cancer tumor among patients that died of other causes:")
print(mean_size_diedother)

sd_size_diedother <- sd(df[df$DSS_CR == 2, ]$size, na.rm = TRUE)
print("SD size of breast cancer tumor among patients that died of other causes:")
print(sd_size_diedother)

qqnorm(df[df$DSS_CR == 0, ]$size, main = "Normal Q-Q Plot for Size and Censored")
qqline(df[df$DSS_CR == 0, ]$size, col = "red", lwd = 2)

qqnorm(df[df$DSS_CR == 1, ]$size, main = "Normal Q-Q Plot for Size and Died of Breast Cancer")
qqline(df[df$DSS_CR == 1, ]$size, col = "red", lwd = 2)

qqnorm(df[df$DSS_CR == 2, ]$size, main = "Normal Q-Q Plot for Size and Died of Other Causes")
qqline(df[df$DSS_CR == 2, ]$size, col = "red", lwd = 2)
# approximately normally distributed for the above

leveneTest(size ~ as.factor(DSS_CR), data = df) #equal variances

print("ANOVA test for whether 'stage' stratified by DSS_CR differs statistically significantly or not")
summary(aov(size ~ as.factor(DSS_CR), data = df))

# age_dx
mean_age_censored <- mean(df[df$DSS_CR == 0, ]$age_dx, na.rm = TRUE)
print("mean age among patients that were censored:")
print(mean_age_censored)

sd_age_censored <- sd(df[df$DSS_CR == 0, ]$age_dx, na.rm = TRUE)
print("SD age among patients that were censored:")
print(sd_age_censored)

mean_age_diedbreast <- mean(df[df$DSS_CR == 1, ]$age_dx, na.rm = TRUE)
print("mean age among patients that died of breast cancer:")
print(mean_age_diedbreast)

sd_age_diedbreast <- sd(df[df$DSS_CR == 1, ]$age_dx, na.rm = TRUE)
print("SD age among patients that died of breast cancer:")
print(sd_age_diedbreast)

mean_age_diedother <- mean(df[df$DSS_CR == 2, ]$age_dx, na.rm = TRUE)
print("mean age among patients that died of other causes:")
print(mean_age_diedother)

sd_age_diedother <- sd(df[df$DSS_CR == 2, ]$age_dx, na.rm = TRUE)
print("SD age among patients that died of other causes:")
print(sd_age_diedother)

qqnorm(df[df$DSS_CR == 0, ]$age_dx, main = "Normal Q-Q Plot for Age and Censored")
qqline(df[df$DSS_CR == 0, ]$age_dx, col = "red", lwd = 2)

qqnorm(df[df$DSS_CR == 1, ]$age_dx, main = "Normal Q-Q Plot for Age and Died of Breast Cancer")
qqline(df[df$DSS_CR == 1, ]$age_dx, col = "red", lwd = 2)

qqnorm(df[df$DSS_CR == 2, ]$age_dx, main = "Normal Q-Q Plot for Age and Died of Other Causes")
qqline(df[df$DSS_CR == 2, ]$age_dx, col = "red", lwd = 2)
# approximately normally distributed for the above

leveneTest(age_dx ~ as.factor(DSS_CR), data = df) #equal variances

print("ANOVA test for whether 'age_dx' stratified by DSS_CR differs statistically significantly or not")
summary(aov(age_dx ~ as.factor(DSS_CR), data = df))

# DSS.time
mean_DSStime_censored <- mean(df[df$DSS_CR == 0, ]$DSS.time, na.rm = TRUE)
print("mean DSS.time among patients that were censored:")
print(mean_DSStime_censored)

sd_DSStime_censored <- sd(df[df$DSS_CR == 0, ]$DSS.time, na.rm = TRUE)
print("SD DSS.time among patients that were censored:")
print(sd_DSStime_censored)

mean_DSStime_diedbreast <- mean(df[df$DSS_CR == 1, ]$DSS.time, na.rm = TRUE)
print("mean DSS.time among patients that died of breast cancer:")
print(mean_DSStime_diedbreast)

sd_DSStime_diedbreast <- sd(df[df$DSS_CR == 1, ]$DSS.time, na.rm = TRUE)
print("SD DSS.time among patients that died of breast cancer:")
print(sd_DSStime_diedbreast)

mean_DSStime_diedother <- mean(df[df$DSS_CR == 2, ]$DSS.time, na.rm = TRUE)
print("mean DSS.time among patients that died of other causes:")
print(mean_DSStime_diedother)

sd_DSStime_diedother <- sd(df[df$DSS_CR == 2, ]$DSS.time, na.rm = TRUE)
print("SD DSS.time among patients that died of other causes:")
print(sd_DSStime_diedother)

qqnorm(df[df$DSS_CR == 0, ]$DSS.time, main = "Normal Q-Q Plot for DSS.time and Censored")
qqline(df[df$DSS_CR == 0, ]$DSS.time, col = "red", lwd = 2)

qqnorm(df[df$DSS_CR == 1, ]$DSS.time, main = "Normal Q-Q Plot for DSS.time and Died of Breast Cancer")
qqline(df[df$DSS_CR == 1, ]$DSS.time, col = "red", lwd = 2)

qqnorm(df[df$DSS_CR == 2, ]$DSS.time, main = "Normal Q-Q Plot for DSS.time and Died of Other Causes")
qqline(df[df$DSS_CR == 2, ]$DSS.time, col = "red", lwd = 2)
# approximately normally distributed for the above

leveneTest(DSS.time ~ as.factor(DSS_CR), data = df) #unequal variances

print("Welch ANOVA test for whether 'DSS.time' stratified by DSS_CR differs statistically significantly or not")
print(oneway.test(DSS.time ~ as.factor(DSS_CR), 
                    data = df, 
                    var.equal = FALSE))