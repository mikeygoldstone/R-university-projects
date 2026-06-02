# --- Load packages ---
library(readxl)

# Import data
df <- read_excel("Nisuit Experiment Results.xlsx", sheet = "sheet 2")

# --- Helper function to clean grouping variables (force 0/1 factor) ---
clean_group <- function(x) {
  x <- round(as.numeric(x))              # convert to numeric & round (handles 0.0/1.0)
  x[x != 0 & x != 1] <- NA               # set anything not 0/1 to NA
  factor(x, levels = c(0,1))             # convert to factor with 2 levels
}

# -----------------------------
# 1) Empathy Memory ~ Emt Group
# -----------------------------
df1 <- data.frame(
  group = clean_group(df$`Emt Group Asn.`),
  score = df$`Empathy Memory Score`
)
df1 <- na.omit(df1)

t_test_result1 <- t.test(score ~ group, data = df1)

# -----------------------------
# 2) General Memory ~ Emt Group
# -----------------------------
df2 <- data.frame(
  group = clean_group(df$`Emt Group Asn.`),
  score = df$`General Memory Score`
)
df2 <- na.omit(df2)

t_test_result2 <- t.test(score ~ group, data = df2)

# -----------------------------
# 3) Factual Memory ~ Cgn Group
# -----------------------------
df3 <- data.frame(
  group = clean_group(df$`Cgn Group Asn.`),
  score = df$`Factual Memory Score`
)
df3 <- na.omit(df3)

t_test_result3 <- t.test(score ~ group, data = df3)

# -----------------------------
# 4) General Memory ~ Cgn Group
# -----------------------------
df4 <- data.frame(
  group = clean_group(df$`Cgn Group Asn.`),
  score = df$`General Memory Score`
)
df4 <- na.omit(df4)

t_test_result4 <- t.test(score ~ group, data = df4)

# --- Print results ---
cat("T-test 1: Empathy Memory by Emt Group\n")
print(t_test_result1)

cat("\nT-test 2: General Memory by Emt Group\n")
print(t_test_result2)

cat("\nT-test 3: Factual Memory by Cgn Group\n")
print(t_test_result3)

cat("\nT-test 4: General Memory by Cgn Group\n")
print(t_test_result4)
