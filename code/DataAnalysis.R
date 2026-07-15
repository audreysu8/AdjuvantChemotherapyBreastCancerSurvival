library(cmprsk)

df <- read.csv("breastcancer.csv")

print("column names of df:")
print(colnames(df))

cif_result <- cuminc(
  ftime = df$DSS.time,
  fstatus = df$DSS_CR,
  group = df$chemo
)

print(cif_result$Tests)

# NOT STATISTICALLY SIGNIFICANT DIFFERENCE BETWEEN CURVES

plot(cif_result)