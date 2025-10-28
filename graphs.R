library(readxl)
library(dplyr)
library(moments)
library(ggplot2)
library(tidyr)
library(officer)

setwd('D:\\simple')
data <- read_excel("SDR.xlsx")

filtered_data <- data %>% filter(COUNTRY_REGION %in% c("CIS", "EU_MEMBERS"))
cleaned_data <- filtered_data %>% select(-SEX, -`Measure code`)
df <- cleaned_data[, colSums(is.na(cleaned_data)) == 0]
df <- as.data.frame(t(df))
colnames(df) <- c('CIS', 'EU')
df <- df[-1, ]
df <- df[-1, ]
df <- df[-1, ]
df$CIS <- as.integer(df$CIS)
df$EU <- as.integer(df$EU)

mean_CIS <- mean(df$CIS, na.rm = TRUE)  
mean_EU <- mean(df$EU, na.rm = TRUE)
median_CIS <- median(df$CIS, na.rm = TRUE)
median_EU <- median(df$EU, na.rm = TRUE)


findMode <- function(x) {
  ta <- table(x)
  tam <- max(ta)
  if (all(ta == tam)) {
    mod <- NA
  } else if (is.numeric(x)) {
    mod <- as.numeric(names(ta)[ta == tam])
  } else {
    mod <- names(ta)[ta == tam]
  }
  return(mod)
}

mode_CIS <- findMode(df$CIS)
mode_EU <- findMode(df$EU)
range_CIS <- range(df$CIS, na.rm = TRUE)
range_EU <- range(df$EU, na.rm = TRUE)
var_CIS <- var(df$CIS, na.rm = TRUE)
var_EU <- var(df$EU, na.rm = TRUE)
sd_CIS <- sd(df$CIS, na.rm = TRUE)
sd_EU <- sd(df$EU, na.rm = TRUE)
IQR_CIS <- IQR(df$CIS, na.rm = TRUE)
IQR_EU <- IQR(df$EU, na.rm = TRUE)
Q1_CIS <- quantile(df$CIS, probs = 0.25, na.rm = TRUE)
Q3_CIS <- quantile(df$CIS, probs = 0.75, na.rm = TRUE)
Q1_EU <- quantile(df$EU, probs = 0.25, na.rm = TRUE)
Q3_EU <- quantile(df$EU, probs = 0.75, na.rm = TRUE)
skewness_CIS <- skewness(df$CIS, na.rm = TRUE)
skewness_EU <- skewness(df$EU, na.rm = TRUE)
kurtosis_CIS <- kurtosis(df$CIS, na.rm = TRUE)
kurtosis_EU <- kurtosis(df$EU, na.rm = TRUE)
d <- 1985:2015 

if (nrow(df) == length(d)) {
  ggplot(df) +
    geom_point(aes(x = d, y = CIS, color = "CIS", shape = "CIS")) +
    geom_line(aes(x = d, y = CIS, color = "CIS", group = 1), linewidth = 0.8) +
    geom_point(aes(x = d, y = EU, color = "EU", shape = "EU")) +
    geom_line(aes(x = d, y = EU, color = "EU", group = 1), linewidth = 0.8) +
    labs(x = "Year", y = "Suicide rates per 100,000 population") + 
    scale_color_manual(values = c("CIS" = "#FF6347", "EU" = "#4682B4")) +  
    scale_shape_manual(values = c("CIS" = 16, "EU" = 17)) +
    theme_minimal() +
    theme(legend.position = "bottom")
} else {
  warning("Length Wrong")
}


means <- data.frame(
  Region = c("CIS", "EU"),
  Mean = c(mean_CIS, mean_EU)
)

ggplot(means, aes(x = Region, y = Mean, fill = Region)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = round(Mean, 1)), 
            vjust = -0.5,              # move text above bar
            size = 4, 
            fontface = "bold") +
  labs(x = "Region", y = "Average suicide rate per 100,000") +
  scale_fill_manual(values = c("CIS" = "#FF6347", "EU" = "#4682B4")) +
  scale_y_continuous(limits = c(0, 25)) +
  theme_minimal() +
  theme(legend.position = "none")


data2 <- read_excel("MSW-2024-MHQ-by-country-WIDE.")

# Reshape from wide to long
data2_long <- data2 %>%
  pivot_longer(
    cols = -Country,
    names_to = "Country2",
    values_to = "MHQ_Score",
    names_repair = "unique"
  )

# Keep only what you need
data2 <- data2_long[, c("Country2", "MHQ_Score")]
colnames(data2) <- c("Country", "MHQ Score")

# ✅ Add grouping for color
data2$Group <- case_when(
  data2$Country %in% c("Kazakhstan", "Uzbekistan", "Russia", "Belarus", "Kyrgyzstan", "Tajikistan") ~ "CIS",
  data2$Country %in% c("Germany", "France", "UK", "United States", "Italy", "Netherlands", "Sweden") ~ "EU/US",
  TRUE ~ "Other"
)

# ✅ Plot
ggplot(data2, aes(x = reorder(Country, `MHQ Score`), y = `MHQ Score`, fill = Group)) +
  geom_bar(stat = "identity", color = "black", width = 0.6) +
  geom_text(aes(label = round(`MHQ Score`, 2)), hjust = -0.2, size = 3) + 
  coord_flip() +
  labs(
    x = "Country",
    y = "MHQ Score",
    fill = "Region"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 8)
  ) +
  scale_fill_manual(
    values = c("CIS" = "#FF6347", "EU/US" = "#4682B4", "Other" = "gray70")
  )

data3 <- read_excel("mhqcategories.xlsx")

data_long <- data3 %>%
  pivot_longer(cols = -`Language Group`, names_to = "Category", values_to = "Percentage")

custom_colors <- c(
  "% Distressed" = "#A00000",
  "% Struggling" = "#FF6B6B",
  "% Enduring" = "#C00000",  
  "% Managing" = "#E00000",  
  "% Succeeding" = "#FFB3B3",
  "% Thriving" = "#FFDFDF"   
)

print(unique(data_long$Category))

ggplot(data_long, aes(x = `Language Group`, y = Percentage, fill = Category)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = round(Percentage, 2)),  
            position = position_dodge(width = 0.9), 
            vjust = 0.3,
            hjust = 0,
            size = 3, 
            angle = 90) + 
  theme_minimal() +
  labs(x = "Language Group", y = "Percentage", fill = "Mental Health Category") +
  scale_fill_manual(values = custom_colors) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
 
data <- read.table("bed.txt", fill = TRUE, header = TRUE)
cis_countries <- c("Armenia", "Azerbaijan", "Belarus", "Kazakhstan", "Kyrgyz Republic", "Moldova", "Russia", "Tajikistan", "Turkmenistan", "Uzbekistan")
cis_data <- data %>%
  filter(country %in% cis_countries & !is.na(psych_beds))
cis_data$year <- as.factor(cis_data$year)

ggplot(cis_data, aes(x = year, y = psych_beds, color = country, shape = country, group = country)) +
  geom_line() +
  geom_point(size = 3) +
  labs(x = "Year", y = "Psychiatric Beds per 100,000 Population") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_color_manual(values = colorRampPalette(c("#FF6347", "#4682B4"))(length(cis_countries))) +
  scale_shape_manual(values = 1:length(cis_countries))

dataonbeds2 <- read_excel("bedseuvscis.xlsx")
countries <- c("EU_MEMBERS", "CIS")
data <- dataonbeds2 %>% filter(COUNTRY_REGION %in% countries)

ggplot(data, aes(x = YEAR, y = VALUE, color = COUNTRY_REGION, shape = COUNTRY_REGION)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_vline(xintercept = 1992, linetype = "dashed", color = "black", linewidth = 0.8) +  # USSR collapse
  annotate("text", x = 1992, y = max(data$VALUE, na.rm = TRUE), 
           label = "USSR Collapse (1992)", 
           vjust = -0.5, hjust = 0, size = 3.5, fontface = "italic") +
  scale_color_manual(values = c("EU_MEMBERS" = "#4682B4", "CIS" = "#FF6347")) +
  scale_shape_manual(values = c(16, 17)) +
  labs(x = "Year", y = "Number of Psychiatric Beds per 100,000 population") +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    legend.position = "bottom"
  )


wide <- read_excel("MSW-2024-MHQ-by-country-WIDE.xlsx")

# Normalize column names (trim, collapse spaces, remove NBSP)
nm <- names(wide) |> str_replace_all("\u00A0", " ") |> str_squish()
names(wide) <- nm

# First column is a label ("MHQ Score (Average)")—rename to avoid collision
names(wide)[1] <- "Metric"

# Long format
data2 <- wide %>%
  pivot_longer(
    cols = -Metric,
    names_to  = "Country",
    values_to = "MHQ_Score",
    values_drop_na = FALSE
  ) %>%
  mutate(
    Country   = str_squish(str_replace_all(Country, "\u00A0", " ")),
    MHQ_Score = parse_number(as.character(MHQ_Score))
  )

# Groups
CIS  <- c("Kazakhstan","Uzbekistan","Russia","Belarus","Kyrgyzstan","Tajikistan")
EUUS <- c("Germany","France","United Kingdom","United States","Italy",
          "Netherlands","Sweden","Spain","Poland","Canada")

data2 <- data2 %>%
  mutate(
    Group = case_when(
      Country %in% CIS  ~ "CIS",
      Country %in% EUUS ~ "EU/US",
      TRUE              ~ "Other"
    )
  )

# Keep only selected "Other" countries (edit list as you like)
KEEP_OTHER <- c("Japan","South Korea","Singapore","Australia","New Zealand",
                "Hong Kong","Switzerland","Israel")

data2_filtered <- data2 %>%
  filter(Group != "Other" | Country %in% KEEP_OTHER) %>%
  filter(!is.na(MHQ_Score))

# Plot
ggplot(data2_filtered, aes(x = reorder(Country, MHQ_Score), y = MHQ_Score, fill = Group)) +
  geom_col(color = "black", width = 0.6) +
  geom_text(aes(label = round(MHQ_Score, 1)), hjust = -0.2, size = 2.8) +
  coord_flip() +
  scale_fill_manual(values = c("CIS"="#FF6347","EU/US"="#4682B4","Other"="gray70")) +
  labs(x = "MHQ Score", y = "Country", fill = "Region",
       title = "Average MHQ Score by Country for 2023") +
  theme_minimal(base_size = 11) +
  theme(axis.text.y = element_text(size = 8)) +
  expand_limits(y = max(data2_filtered$MHQ_Score, na.rm = TRUE) + 5)

beds <- read_excel("bedsdata.xlsx")

keep_codes <- c(
  "ARM",  # Armenia
  "AZE",  # Azerbaijan
  "BLR",  # Belarus
  "KAZ",  # Kazakhstan
  "MDA",  # Republic of Moldova
  "TJK",  # Tajikistan
  "TKM",  # Turkmenistan
  "UZB"   # Uzbekistan
)

beds_filtered <- beds %>%
  filter(COUNTRY_REGION %in% keep_codes)

# 3. Map codes -> pretty names for legend and labels
code_to_name <- c(
  "ARM" = "Armenia",
  "AZE" = "Azerbaijan",
  "BLR" = "Belarus",
  "KAZ" = "Kazakhstan",
  "MDA" = "Moldova",
  "TJK" = "Tajikistan",
  "TKM" = "Turkmenistan",
  "UZB" = "Uzbekistan"
)

beds_plot <- beds_filtered %>%
  mutate(
    country = code_to_name[COUNTRY_REGION],
    year = YEAR,
    psych_beds = VALUE
  )

ggplot(
  beds_plot,
  aes(x = year,
      y = psych_beds,
      color = country,
      shape = country,
      group = country)
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  labs(
    x = "Year",
    y = "Psychiatric beds per 100 000 population",
    color = "Country",
    shape = "Country"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right"
  )

