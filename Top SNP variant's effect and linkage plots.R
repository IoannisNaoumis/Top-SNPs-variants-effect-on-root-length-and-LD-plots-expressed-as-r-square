

data <- read_excel("gwas_variants_r2.xlsx", sheet = 1)
# View first rows
head(data)

# View column names
colnames(data)

# Or structure (columns + types)
str(data)

data$PHENOTYPE <- as.numeric(data$PHENOTYPE)

# Keep only 0 and 2 (exclude heterozygous 1)
df <- subset(data, `4_10402124_A` %in% c(0, 2))

# Convert genotype to factor with labels
df$genotype <- factor(df$`4_10402124_A`,
                      levels = c(0, 2),
                      labels = c("Reference (0)", "Alternative (2)"))

# Boxplot
boxplot(PHENOTYPE ~ genotype,
        data = df,
        xlab = "Genotype",
        ylab = "Residual Phenotype",
        col = c("lightblue", "salmon"))


# Read second sheet
data2 <- read_excel("gwas_variants_r2.xlsx", sheet = 2)

# Ensure PHENOTYPE is numeric
data2$PHENOTYPE <- as.numeric(data2$PHENOTYPE)

# Keep only homozygous genotypes (0 and 2)
df2 <- subset(data2, `1_22993444_A` %in% c(0, 2))

# Convert genotype to factor
df2$genotype <- factor(df2$`1_22993444_A`,
                       levels = c(0, 2),
                       labels = c("Reference (0)", "Alternative (2)"))

# Boxplot
boxplot(PHENOTYPE ~ genotype,
        data = df2,
        xlab = "Genotype",
        ylab = "Phenotype Ratio",
        col = c("lightgreen", "orange"))


# Read sheet 3
data3 <- read_excel("gwas_variants_r2.xlsx", sheet = 3)

# View first rows
head(data3)

# View column names
colnames(data3)

# Check structure
str(data3)

# Remove missing values
df3 <- subset(data3, !is.na(R2) & !is.na(BP_B))

# Create R-squared column
df3$R_squared <- df3$R2^2

# Color points based on R-squared threshold
df3$col <- ifelse(df3$R_squared > 0.6, "red", "black")

# Scatter plot (x = BP_B, y = R-squared)
plot(df3$BP_B, df3$R_squared,
     xlab = "position",
     ylab = expression(R^2),
     pch = 16,
     col = df3$col)

# Dashed horizontal red line at R^2 = 0.6
abline(h = 0.6, col = "red", lwd = 2, lty = 2)


# Read sheet 4
data4 <- read_excel("gwas_variants_r2.xlsx", sheet = 4)

# Remove missing values
df4 <- subset(data4, !is.na(R2) & !is.na(BP_B))

# Create R-squared column
df4$R_squared <- df4$R2^2

# Color points based on R-squared threshold
df4$col <- ifelse(df4$R_squared > 0.6, "red", "black")

# Scatter plot (x = BP_B, y = R-squared)
plot(df4$BP_B, df4$R_squared,
     xlab = "position",
     ylab = expression(R^2),
     pch = 16,
     col = df4$col)

# Dashed horizontal red line at R^2 = 0.6
abline(h = 0.6, col = "red", lwd = 2, lty = 2)

