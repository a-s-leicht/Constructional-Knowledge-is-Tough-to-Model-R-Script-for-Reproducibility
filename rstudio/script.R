# ==============================================================================
# AUTHOR
# ==============================================================================

# Arthur Leicht
# Université de Lille
# This work is licensed under a ‘CC BY 4.0’ licence.


# ==============================================================================
# NOTES
# ==============================================================================

# Only the information relevant to the present study has been retained in
# this script to keep its length manageable. All exploratory analyses and
# results not used in the study have been omitted.


# ==============================================================================
# SYSTEM MAINTENANCE
# ==============================================================================

# The following commands are for updating R manually.
# They should not be executed as part of the analysis.

# install.packages("installr")
# library(installr)
# updateR()


# ==============================================================================
# SET-UP
# ==============================================================================

# Specify the working directory where the data file is located
# setwd("path/to/your/folder")

# Install packages if they are not already installed (run once)
# install.packages("ggplot2")
# install.packages("ggthemes")
# install.packages("viridis")
# install.packages("lme4")
# install.packages("emmeans")
# install.packages("rcompanion")
# install.packages("car")
# install.packages("ggeffects")

# Update all installed packages to their latest versions
# update.packages(ask = FALSE, checkBuilt = TRUE)

# Display the list of currently installed packages (for reference)
installed.packages()

# Load the required packages into the R session
library(ggplot2)
library(ggthemes)
library(viridis)
library(lme4)
library(emmeans)
library(rcompanion)
library(car)
library(ggeffects)


# ==============================================================================
# DATA IMPORT
# ==============================================================================

# Read the CSV file while skipping the first 19 lines (metadata)
data <- read.csv(
  "data_v1_0_3 - Sheet1.csv", 
  skip = 19, 
  header = TRUE, 
  stringsAsFactors = FALSE)

# Keep only the coded columns (without metadata)
data <- data[, 1:27]

# Assign explicit and meaningful column names to the dataset
colnames(data) <- c(
  "item_number",
  "token_validity",
  "alternant_type",
  "alternant_subtype",
  "predicate_class",
  "lexical_item",
  "tough_subject",
  "tough_subject_length",
  "tough_subject_form",
  "test",
  "comments",
  "number",
  "file",
  "left",
  "node",
  "right",
  "text_id",
  "sentence_number",
  "mode",
  "genre",
  "inter_speaker_relationships",
  "gender",
  "age_range",
  "socio_economic_category",
  "education",
  "dialect",
  "dialect_details"
)

# View first rows of dataset
head(data)


# ==============================================================================
# FACTOR LEVELS AND ORDERING
# ==============================================================================

# Collapse and rename levels of factors
data$inter_speaker_relationships[data$inter_speaker_relationships %in% c(
  "colleagues",
  "acquaintances",
  "strangers")] <- "distant"

data$inter_speaker_relationships[data$inter_speaker_relationships %in% c(
  "friends, wider family circle")] <- "neutral"

data$inter_speaker_relationships[data$inter_speaker_relationships %in% c(
  "close family, partners, very close friends")] <- "close"

data$age_range[data$age_range %in% c(
  "11-18",
  "19-29")] <- "younger"

data$age_range[data$age_range %in% c(
  "30-39",
  "40-49",
  "50-59")] <- "middle_aged"

data$age_range[data$age_range %in% c(
  "60-69",
  "70-79",
  "80-89")] <- "older"

data$socio_economic_category[data$socio_economic_category %in% c(
  "C1",
  "C2",
  "D")] <- "C1_C2_D"

data$education[data$education %in% c(
  "2-secondary",
  "3-sixthform")] <- "pre_university"

data$education[data$education %in% c(
  "4-graduate")] <- "graduate"

data$education[data$education %in% c(
  "5-postgrad")] <- "postgraduate"

data$dialect_details[data$dialect_details %in% c(
  "Liverpool",
  "North East England",
  "North West England",
  "Yorkshire")] <- "north"

data$dialect_details[data$dialect_details %in% c(
  "East Midlands",
  "West Midlands")] <- "midlands"

data$dialect_details[data$dialect_details %in% c(
  "London",
  "South East England",
  "South West England",
  "East England")] <- "south"

data$dialect_details[data$dialect_details %in% c(
  "Scotland",
  "Wales",
  "Republic of Ireland",
  "non-UK")] <- "non_english"

# Define the global order of factors
data$token_validity <- factor(
  data$token_validity,
  levels = c("invalid", "valid"),
  ordered = FALSE
)

data$alternant_type <- factor(
  data$alternant_type,
  levels = c(
    "noise",
    "ambiguous",
    "base",
    "extraposition",
    "raising",
    "omission"
  ),
  ordered = FALSE
)

data$predicate_class <- factor(
  data$predicate_class,
  levels = c("tough_class", "worth_class", "take_time"),
  ordered = FALSE
)

data$lexical_item <- factor(
  data$lexical_item,
  levels = c("easy", "hard", "difficult", "worth", "take"),
  ordered = FALSE
)

data$tough_subject_form <- factor(
  data$tough_subject_form,
  levels = c("lexical", "pronominal"),
  ordered = FALSE
)

data$mode <- factor(
  data$mode,
  levels = c("writing", "speech"),
  ordered = FALSE
)

data$genre <- factor(
  data$genre,
  levels = c(
    "academic prose",
    "official documents",
    "fiction",
    "newspapers",
    "magazines",
    "informal speech",
    "elanguage"
  ),
  ordered = FALSE
)

data$inter_speaker_relationships <- factor(
  data$inter_speaker_relationships,
  levels = c("distant", "neutral", "close"),
  ordered = TRUE
)

data$gender <- factor(
  data$gender,
  levels = c("female", "male"),
  ordered = FALSE
)

data$age_range <- factor(
  data$age_range,
  levels = c("younger", "middle_aged", "older"),
  ordered = TRUE
)

data$socio_economic_category <- factor(
  data$socio_economic_category,
  levels = c("E", "C1_C2_D", "B", "A"),
  ordered = TRUE
)

data$education <- factor(
  data$education,
  levels = c("pre_university", "graduate", "postgraduate"),
  ordered = TRUE
)

data$dialect_details <- factor(
  data$dialect_details,
  levels = c("south", "midlands", "north", "non_english"),
  ordered = FALSE
)


# ==============================================================================
# CLEANING
# ==============================================================================

# ------------------------------------------------------------------------------
# REMOVAL OF IRRELEVANT DATA
# ------------------------------------------------------------------------------

# Create a working copy of the dataset to preserve the original data
data_clean <- data

# Remove rows where the token_validity is missing (NA values)
data_clean <- subset(data_clean, token_validity != "na")
data_clean <- subset(data_clean, !is.na(token_validity))

# Inspect the distribution of values, including missing ones
table(data_clean$token_validity, useNA = "ifany")


# ------------------------------------------------------------------------------
# FOCUS ON RELEVANT ALTERNANT TYPES
# ------------------------------------------------------------------------------

# Create a working copy of the dataset to preserve the original data
data_main <- data_clean

# Keep only the rows where the alternant_type is one of the relevant categories ("raising" or "extraposition")
data_main <- subset(
  data_main,
  alternant_type %in% c("extraposition", "raising")
)

# Define the data_main order of alternant_type
data_main$alternant_type <- factor(
  data_main$alternant_type,
  levels = c("extraposition", "raising"),
  ordered = FALSE
)

# Inspect the remaining alternant_type values
table(data_main$alternant_type)


# ------------------------------------------------------------------------------
# FOCUS ON RELEVANT ALTERNANT SUBTYPES
# ------------------------------------------------------------------------------

# Create a working copy of the dataset to preserve the original data
data_restricted <- data_main

# Keep only the rows where the alternant_subtype is one of the relevant categories ("etc" or "osr")
data_restricted <- subset(
  data_restricted,
  alternant_subtype %in% c("etc", "pp_intransitive_etc", "pp_intransitive_osr", "osr")
)

# Inspect the remaining alternant_subtype values
table(data_restricted$alternant_subtype)


# ------------------------------------------------------------------------------
# FOCUS ON SPOKEN DATA
# ------------------------------------------------------------------------------

# Create a working copy of the dataset to preserve the original data
data_spoken <- data_main

# Keep only the rows where the mode is speech
data_spoken <- subset(data_spoken, mode == "speech")

# Inspect the remaining alternant_type values
table(data_spoken$alternant_type)


# ==============================================================================
# DATA DISTRIBUTION
# ==============================================================================

# ------------------------------------------------------------------------------
# CROSSTABULATION AND PROPORTIONS: TOKEN VALIDITY
# ------------------------------------------------------------------------------

# Build count tables of token_validity by lexical_item
tab_cnt_cln_tkn_lex <- table(data_clean$token_validity,data_clean$lexical_item)

# Display the raw counts
tab_cnt_cln_tkn_lex

# Convert counts to proportions
tab_prop_cln_tkn_lex <- prop.table(tab_cnt_cln_tkn_lex, margin = 2)

# Display the proportions
tab_prop_cln_tkn_lex

# Convert proportions to percentages and round to two decimal places
tab_pct_cln_tkn_lex <- round(tab_prop_cln_tkn_lex * 100, 2)

# Display the percentage tables
tab_pct_cln_tkn_lex


# ------------------------------------------------------------------------------
# CROSSTABULATION AND PROPORTIONS: ALTERNANT TYPES
# ------------------------------------------------------------------------------

# Build count tables of alternant_type by lexical_item
tab_cnt_cln_altt_lex <- table(data_clean$alternant_type,data_clean$lexical_item)

# Display the raw counts
tab_cnt_cln_altt_lex

# Convert counts to proportions within combination
tab_prop_cln_altt_lex <- prop.table(tab_cnt_cln_altt_lex, margin = 2)

# Display the proportions
tab_prop_cln_altt_lex

# Convert proportions to percentages and round to two decimal places
tab_pct_cln_altt_lex <- round(tab_prop_cln_altt_lex * 100, 2)

# Display the percentage tables
tab_pct_cln_altt_lex


# ------------------------------------------------------------------------------
# RELATIVE FREQUENCIES (PER 1M) OF ALTERNANT TYPES BY SUBCORPUS AND LEXICAL ITEM
# ------------------------------------------------------------------------------

# Define the desired order of lexical items for the coefficients
data_clean$lexical_item <- factor(
  data_clean$lexical_item,
  levels = c("easy", "hard", "difficult", "worth", "take")
)

# Build a cross table of alternant_type counts by lexical_item and mode
tab_cnt_cln_altt_lex_mod <- table(data_clean$alternant_type, data_clean$lexical_item, data_clean$mode)

# Display the raw counts
tab_cnt_cln_altt_lex_mod

# Convert counts to proportions within each combination
tab_prop_cln_altt_lex_mod <- prop.table(tab_cnt_cln_altt_lex_mod, margin = c(2, 3))

# Display the proportions
tab_prop_cln_altt_lex_mod

# Convert proportions to percentages and round to two decimal places
tab_pct_cln_altt_lex_mod <- round(tab_prop_cln_altt_lex_mod * 100, 2)

# Display the percentage table
tab_pct_cln_altt_lex_mod

# Calculation of the relative frequencies (per 1M)
# Scaling coefficients
mult_rel_freq_spk  <- c(194.0504691, 279.5362947, 128.1109893, 129.9949745, 231.7301719)
mult_rel_freq_wrt <- c(228.6791665, 328.961116, 159.1117564, 153.9132128, 223.9573452)

# Copy to avoid modifying the original
tab_rel_freq <- tab_prop_cln_altt_lex_mod

# Order of the columns in each slice
col_cln_altt_lex_mod <- colnames(tab_prop_cln_altt_lex_mod)

# Multiplication for writing
tab_rel_freq[, col_cln_altt_lex_mod, "writing"] <-
  sweep(tab_prop_cln_altt_lex_mod[, col_cln_altt_lex_mod, "writing"], 2, mult_rel_freq_wrt, `*`)

# Multiplication for speech
tab_rel_freq[, col_cln_altt_lex_mod, "speech"] <-
  sweep(tab_prop_cln_altt_lex_mod[, col_cln_altt_lex_mod, "speech"], 2, mult_rel_freq_spk, `*`)

# Display the relative frequency table
tab_rel_freq

# Convert the 3-way relative frequency table to a data frame for plotting
df_rel_freq <- as.data.frame(tab_rel_freq)

# Rename columns for clarity
colnames(df_rel_freq) <- c("alternant_type", "lexical_item", "mode", "rel_freq")

# Heatmap: relative frequency of alternant type by lexical item, faceted by mode
ggplot(df_rel_freq, aes(x = lexical_item, y = alternant_type, fill = rel_freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(rel_freq, 2)), size = 3, color = "white") +
  facet_grid(. ~ mode) +
  labs(
    title = "Relative Frequency (per million tokens) of Alternant Type by Lexical Item and Mode",
    x = "Lexical Item",
    y = "Alternant Type",
    fill = "Rel. Freq. (per 1M)"
  ) +
  theme_bw() +
  scale_fill_viridis_c(trans = "sqrt")


# ==============================================================================
# EXTRA-LINGUISTIC FACTORS
# ==============================================================================

# ------------------------------------------------------------------------------
# GLMER: SOCIO-DEMOGRAPHIC FACTORS (FULL ADDITIVE MODEL)
# ------------------------------------------------------------------------------

# Fit a mixed-effects logistic regression model
glmer_add_spk_altt_sociodemographic <- glmer(
  alternant_type ~ gender + age_range +
    socio_economic_category + education + dialect_details +
    (1 | text_id) + (1 | lexical_item),
  data = data_spoken,
  family = binomial
)

# Display the model summary
summary(glmer_add_spk_altt_sociodemographic, correlation = TRUE)

# Compute odds ratios
exp(fixef(glmer_add_spk_altt_sociodemographic))

# Compute confidence intervals
exp(confint(glmer_add_spk_altt_sociodemographic, method = "Wald", parm = "beta_"))


# ------------------------------------------------------------------------------
# MODEL REFINEMENT: BACKWARD STEPWISE SELECTION (LRT)
# ------------------------------------------------------------------------------

# Evaluate the contribution of each fixed effect in the full spoken model
drop1(glmer_add_spk_altt_sociodemographic, test = "Chisq")

# Refit the model without the weakest predictor (highest p-value in LRT)
glmer_add_spk_altt_sociodemographic_reduced <- update(glmer_add_spk_altt_sociodemographic, . ~ . - age_range)

# Evaluate the contribution of each fixed effect in the reduced model
drop1(glmer_add_spk_altt_sociodemographic_reduced, test = "Chisq")

# Refit the model without the weakest predictor (highest p-value in LRT)
glmer_add_spk_altt_sociodemographic_reduced <- update(glmer_add_spk_altt_sociodemographic_reduced, . ~ . - socio_economic_category)

# Evaluate the contribution of each fixed effect in the reduced model
drop1(glmer_add_spk_altt_sociodemographic_reduced, test = "Chisq")

# Refit the model without the weakest predictor (highest p-value in LRT)
glmer_add_spk_altt_sociodemographic_reduced <- update(glmer_add_spk_altt_sociodemographic_reduced, . ~ . - education)

# Evaluate the contribution of each fixed effect in the reduced model
drop1(glmer_add_spk_altt_sociodemographic_reduced, test = "Chisq")

# Compare AIC values between the full and reduced models
AIC(glmer_add_spk_altt_sociodemographic, glmer_add_spk_altt_sociodemographic_reduced)

# Perform likelihood ratio test to assess whether the removal is justified
anova(glmer_add_spk_altt_sociodemographic, glmer_add_spk_altt_sociodemographic_reduced, test = "Chisq")

# Display the model summary
summary(glmer_add_spk_altt_sociodemographic_reduced, correlation = TRUE)

# Compute odds ratios
exp(fixef(glmer_add_spk_altt_sociodemographic_reduced))

# Compute confidence intervals
exp(confint(glmer_add_spk_altt_sociodemographic_reduced, method = "Wald", parm = "beta_"))

# Compute estimated marginal means for gender and dialect_details
emm_add_spk_altt_sociodemographic_reduced <- emmeans(glmer_add_spk_altt_sociodemographic_reduced, ~ gender + dialect_details, type = "response")

# Display the estimated marginal means
emm_add_spk_altt_sociodemographic_reduced

# Compute pairwise comparisons between factor levels
pairs(emm_add_spk_altt_sociodemographic_reduced)


# ------------------------------------------------------------------------------
# CHECKING FOR COLLINEARITY: GENDER & DIALECT
# ------------------------------------------------------------------------------

# Cross-tabulation of gender and dialect_details (the best predictor after gender)
tab_cnt_spk_gnd_dia <- table(data_spoken$gender, data_spoken$dialect_details)

# Display count table
tab_cnt_spk_gnd_dia

# Convert counts to proportions within dialect_details (column-wise)
tab_prop_spk_gnd_dia <- prop.table(tab_cnt_spk_gnd_dia, margin = 2)

# Display proportion table
tab_prop_spk_gnd_dia

# Convert proportions to percentages and round
tab_pct_spk_gnd_dia <- round(tab_prop_spk_gnd_dia * 100, 2)

# Display percentage table
tab_pct_spk_gnd_dia

# Chi-square test of independence (Use simulated p-value if expected counts are small)
chisq.test(tab_cnt_spk_gnd_dia, simulate.p.value = TRUE)

# Measure association strength (Cramér's V)
cramerV(tab_cnt_spk_gnd_dia)


# ------------------------------------------------------------------------------
# GLMER: SOCIO-DEMOGRAPHIC FACTORS (GENDER * DIALECT)
# ------------------------------------------------------------------------------

# Fit a mixed-effects logistic regression model
glmer_int_spk_altt_gnd_dia <- glmer(
  alternant_type ~ gender * dialect_details + (1 | text_id) + (1 | lexical_item),
  data = data_spoken,
  family = binomial
)

# Compute VIFs for the fixed effects
vif(glmer_int_spk_altt_gnd_dia)

# Display the model summary
summary(glmer_int_spk_altt_gnd_dia, correlation = TRUE)

# Compute odds ratios for the fixed effects
exp(fixef(glmer_int_spk_altt_gnd_dia))

# Compute confidence intervals
exp(confint(glmer_int_spk_altt_gnd_dia, method = "Wald", parm = "beta_"))

# Compute estimated marginal means for the interaction
emm_int_spk_altt_gnd_dia <- emmeans(glmer_int_spk_altt_gnd_dia, ~ gender * dialect_details, type = "response")

# Display the estimated marginal means
emm_int_spk_altt_gnd_dia

# Compute pairwise comparisons for the interaction
pairs(emm_int_spk_altt_gnd_dia)

# Compute pairwise comparisons of gender within each dialect_details
pairs(emmeans(glmer_int_spk_altt_gnd_dia, ~ gender | dialect_details, type = "response"))

# Compute pairwise comparisons of dialect_details within each gender
pairs(emmeans(glmer_int_spk_altt_gnd_dia, ~ dialect_details | gender, type = "response"))


# ------------------------------------------------------------------------------
# CROSSTABULATION AND PROPORTIONS: MARGINAL TRENDS
# ------------------------------------------------------------------------------

# Create count tables
tab_cnt_spk_altt_age <- table(data_spoken$alternant_type, data_spoken$age_range)
tab_cnt_spk_altt_sec <- table(data_spoken$alternant_type, data_spoken$socio_economic_category)
tab_cnt_spk_altt_edu <- table(data_spoken$alternant_type, data_spoken$education)

# Display count tables
tab_cnt_spk_altt_age
tab_cnt_spk_altt_sec
tab_cnt_spk_altt_edu

# Create proportion tables (proportion within each factor level)
tab_prop_spk_altt_age <- prop.table(tab_cnt_spk_altt_age, margin = 2)
tab_prop_spk_altt_sec <- prop.table(tab_cnt_spk_altt_sec, margin = 2)
tab_prop_spk_altt_edu <- prop.table(tab_cnt_spk_altt_edu, margin = 2)

# Display proportion tables
tab_prop_spk_altt_age
tab_prop_spk_altt_sec
tab_prop_spk_altt_edu

# Convert proportions to percentages
tab_pct_spk_altt_age <- round(tab_prop_spk_altt_age * 100, 2)
tab_pct_spk_altt_sec <- round(tab_prop_spk_altt_sec * 100, 2)
tab_pct_spk_altt_edu <- round(tab_prop_spk_altt_edu * 100, 2)

# Display percentage tables
tab_pct_spk_altt_age
tab_pct_spk_altt_sec
tab_pct_spk_altt_edu

# Convert proportion tables to data frames for plotting
df_prop_spk_altt_age <- as.data.frame(tab_prop_spk_altt_age)
df_prop_spk_altt_sec <- as.data.frame(tab_prop_spk_altt_sec)
df_prop_spk_altt_edu <- as.data.frame(tab_prop_spk_altt_edu)

# Rename columns for clarity
colnames(df_prop_spk_altt_age) <- c("alternant_type", "age_range", "proportion")
colnames(df_prop_spk_altt_sec) <- c("alternant_type", "socio_economic_category", "proportion")
colnames(df_prop_spk_altt_edu) <- c("alternant_type", "education", "proportion")

# Plot: age range
ggplot(df_prop_spk_altt_age, aes(x = age_range, y = proportion, fill = alternant_type)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(
    title = "Proportion of Main Alternant Type by Age Range",
    x = "Age Range",
    y = "Proportion",
    fill = "Alternant Type"
  ) +
  theme_bw() +
  scale_fill_viridis_d()

# Plot: socio-economic category
ggplot(df_prop_spk_altt_sec, aes(x = socio_economic_category, y = proportion, fill = alternant_type)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(
    title = "Proportion of Main Alternant Type by Socio-Economic Category",
    x = "Socio-Economic Category",
    y = "Proportion",
    fill = "Alternant Type"
  ) +
  theme_bw() +
  scale_fill_viridis_d()

# Plot: education
ggplot(df_prop_spk_altt_edu, aes(x = education, y = proportion, fill = alternant_type)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(
    title = "Proportion of Main Alternant Type by Education",
    x = "Education",
    y = "Proportion",
    fill = "Alternant Type"
  ) +
  theme_bw() +
  scale_fill_viridis_d()


# ==============================================================================
# LINGUISTIC FACTORS
# ==============================================================================

# ------------------------------------------------------------------------------
# GLMER: LINGUISTIC FACTORS (LEXICAL ITEM + (MODE V.S. GENRE))
# ------------------------------------------------------------------------------

# Fit a mixed-effects logistic regression model
glmer_add_mn_altt_lex_mod <- glmer(
  alternant_type ~ lexical_item + mode + (1 | text_id),
  data = data_main,
  family = binomial
)

# Display the model summary
summary(glmer_add_mn_altt_lex_mod, correlation = TRUE)

# Fit a refined mixed-effects logistic regression model
glmer_add_mn_altt_lex_gen <- glmer(
  alternant_type ~ lexical_item + genre + (1 | text_id),
  data = data_main,
  family = binomial
)

# Check whether the random-effects structure is singular
isSingular(glmer_add_mn_altt_lex_gen)

# Check convergence robustness across different optimisers
allFit(glmer_add_mn_altt_lex_gen)

# Display the model summary
summary(glmer_add_mn_altt_lex_gen, correlation = TRUE)

# Compare AIC values between the mode and genre models
AIC(glmer_add_mn_altt_lex_mod, glmer_add_mn_altt_lex_gen)

# Perform likelihood ratio test to assess whether the substitution is justified
anova(glmer_add_mn_altt_lex_mod, glmer_add_mn_altt_lex_gen, test = "Chisq")


# ------------------------------------------------------------------------------
# GLMER: LINGUISTIC FACTORS (LEXICAL ITEM + GENRE)
# ------------------------------------------------------------------------------

# Display the model summary
summary(glmer_add_mn_altt_lex_gen, correlation = TRUE)

# Compute odds ratios for the fixed effects
exp(fixef(glmer_add_mn_altt_lex_gen))

# Compute confidence intervals
exp(confint(glmer_add_mn_altt_lex_gen, method = "Wald", parm = "beta_"))

# Compute estimated marginal means for genre and lexical item
emm_add_mn_altt_lex_gen <- emmeans(glmer_add_mn_altt_lex_gen, ~ genre + lexical_item, type = "response")

# Display the estimated marginal means
emm_add_mn_altt_lex_gen

# Compute pairwise comparisons between factor levels
pairs(emm_add_mn_altt_lex_gen)

# Convert estimated marginal means to a data frame for more flexible plotting
df_emm_add_mn_altt_lex_gen <- as.data.frame(emm_add_mn_altt_lex_gen)

# Order factor levels for plots
# lexical_item
df_emm_add_mn_altt_lex_gen$lexical_item <- factor(
  df_emm_add_mn_altt_lex_gen$lexical_item,
  levels = c("take", "difficult", "hard", "easy", "worth"),
  ordered = FALSE
)

# Create a custom additive plot with confidence intervals
ggplot(df_emm_add_mn_altt_lex_gen, aes(x = genre, y = prob, colour = lexical_item, group = lexical_item)) +
  geom_point(position = position_dodge(width = 0.3)) +
  geom_line(position = position_dodge(width = 0.3)) +
  geom_errorbar(
    aes(ymin = asymp.LCL, ymax = asymp.UCL),
    width = 0.2,
    position = position_dodge(width = 0.3)
  ) +
  labs(
    title = "Predicted Probabilities of Raising by Genre and Lexical Item with Confidence Intervals",
    x = "Genre",
    y = "Predicted Probability (Raising)",
    colour = "Lexical Item"
  ) +
  theme_bw() +
  scale_colour_viridis_d()


# ------------------------------------------------------------------------------
# CROSSTABULATION AND PROPORTIONS: MARGINAL TRENDS
# ------------------------------------------------------------------------------

# Create count tables
tab_cnt_spk_altt_isr <- table(data_spoken$alternant_type, data_spoken$inter_speaker_relationships)

# Display count tables
tab_cnt_spk_altt_isr

# Create proportion tables (proportion within each factor level)
tab_prop_spk_altt_isr <- prop.table(tab_cnt_spk_altt_isr, margin = 2)

# Display proportion tables
tab_prop_spk_altt_isr

# Convert proportions to percentages
tab_pct_spk_altt_isr <- round(tab_prop_spk_altt_isr * 100, 2)

# Display percentage tables
tab_pct_spk_altt_isr

# Convert proportion tables to data frames for plotting
df_prop_spk_altt_isr <- as.data.frame(tab_prop_spk_altt_isr)

# Rename columns for clarity
colnames(df_prop_spk_altt_isr) <- c("alternant_type", "inter_speaker_relationships", "proportion")

# Plot: inter-speaker relationships
ggplot(df_prop_spk_altt_isr, aes(x = inter_speaker_relationships, y = proportion, fill = alternant_type)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(
    title = "Proportion of Main Alternant Type by Inter-Speaker Relationships",
    x = "Inter-Speaker Relationships",
    y = "Proportion",
    fill = "Alternant Type"
  ) +
  theme_bw() +
  scale_fill_viridis_d()


# ------------------------------------------------------------------------------
# SUMMARY: TOUGH-SUBJECT LENGTH (ALTERNANT TYPE + MODE)
# ------------------------------------------------------------------------------

# Calculate descriptive statistics (Min., Q1, Median, Mean, Q3, Max.)
aggregate(
  tough_subject_length ~ alternant_type + mode,
  data = data_restricted,
  FUN = summary
)

# Create violin plot
ggplot(data_restricted, aes(x = alternant_type, y = tough_subject_length, fill = alternant_type)) +
  geom_violin(trim = FALSE, alpha = 0.7) +
  geom_boxplot(
    width = 0.10,
    outlier.shape = NA,
    fill = "white",
    colour = "black",
    alpha = 0.9,
    show.legend = FALSE
  ) +
  geom_jitter(
    aes(colour = alternant_type),
    width = 0.3,
    alpha = 0.3,
    size = 1.0,
    show.legend = FALSE
  ) +
  facet_grid(. ~ mode) +
  labs(
    title = "Distribution of Tough-Subject Length by Main Alternant Type and Mode",
    x = "Alternant Type",
    y = "Tough-Subject Length",
    fill = "Alternant Type"
  ) +
  coord_cartesian(ylim = c(0, 15)) +
  scale_y_continuous(
    breaks = c(0:5, 10, 15)
  ) +
  theme_bw() +
  scale_fill_viridis_d() +
  scale_colour_viridis_d()


# ------------------------------------------------------------------------------
# GLMER: LINGUISTIC FACTORS (TOUGH-SUBJECT LENGTH * TOUGH-SUBJECT FORM * MODE)
# ------------------------------------------------------------------------------

# Fit the model
glmer_add_rst_altt_tsl_tsf_mod <- glmer(
  alternant_type ~ tough_subject_length * tough_subject_form * mode + (1 | text_id) + (1 | lexical_item),
  data = data_restricted,
  family = binomial
)

# Checking for multicollinearity
vif(glmer_add_rst_altt_tsl_tsf_mod)

# Calculate adjusted GVIF for the fixed effects
sqrt(vif(glmer_add_rst_altt_tsl_tsf_mod))

# Refit two models to compare
glmer_int_rst_altt_tsf_mod <- glmer(
  alternant_type ~ tough_subject_form * mode + (1 | text_id) + (1 | lexical_item),
  data = data_restricted,
  family = binomial
)

glmer_int_rst_altt_tsl_mod <- glmer(
  alternant_type ~ tough_subject_length * mode + (1 | text_id) + (1 | lexical_item),
  data = data_restricted,
  family = binomial
)

# Compare AIC values between the tough_subject_form and tough_subject_length models
AIC(glmer_int_rst_altt_tsf_mod, glmer_int_rst_altt_tsl_mod)

# Perform likelihood ratio test to assess whether the substitution is justified
anova(glmer_int_rst_altt_tsf_mod, glmer_int_rst_altt_tsl_mod, test = "Chisq")


# ------------------------------------------------------------------------------
# GLMER: LINGUISTIC FACTORS (TOUGH-SUBJECT LENGTH * MODE)
# ------------------------------------------------------------------------------

# Display the model summary
summary(glmer_int_rst_altt_tsl_mod, correlation = TRUE)

# Compute odds ratios
exp(fixef(glmer_int_rst_altt_tsl_mod))

# Compute confidence intervals
exp(confint(glmer_int_rst_altt_tsl_mod, method = "Wald", parm = "beta_"))

# Compute predicted probabilities across tough_subject_length and mode
pred_int_rst_altt_tsl_mod <- ggpredict(
  glmer_int_rst_altt_tsl_mod,
  terms = c("tough_subject_length [1:60]", "mode")
)

# Display predicted values
print(pred_int_rst_altt_tsl_mod, n = Inf)

# Convert predicted values to data frame
df_pred_int_rst_altt_tsl_mod <- as.data.frame(pred_int_rst_altt_tsl_mod)
df_pred_int_rst_altt_tsl_mod <- subset(
  df_pred_int_rst_altt_tsl_mod,
  x %in% c(1:5, seq(10, 60, 5))
)

# Create a plot of predicted probabilities with confidence intervals
ggplot(
  df_pred_int_rst_altt_tsl_mod,
  aes(
    x = x,
    y = predicted,
    colour = group,
    group = group
  )
) +
  geom_point(position = position_dodge(width = 0.25)) +
  geom_line(position = position_dodge(width = 0.25)) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = group),
    alpha = 0.15,
    colour = NA,
    position = position_dodge(width = 0.25)
  ) +
  labs(
    title = "Predicted Probabilities of Raising by Tough-Subject Length and Mode",
    x = "Tough-Subject Length",
    y = "Predicted Probability (Raising)",
    colour = "Mode",
    fill = "Mode"
  ) +
  coord_cartesian(xlim = c(0, 15)) +
  scale_x_continuous(
    breaks = c(0:5, 10, 15)
  ) +
  theme_bw() +
  scale_colour_viridis_d() +
  scale_fill_viridis_d()


# ------------------------------------------------------------------------------
# GLMER: LINGUISTIC FACTORS (TOUGH-SUBJECT FORM)
# ------------------------------------------------------------------------------

# Fit the model
glmer_add_rst_altt_tsf <- glmer(
  alternant_type ~ tough_subject_form + (1 | text_id) + (1 | lexical_item),
  data = data_restricted,
  family = binomial
)

# Display the model summary
summary(glmer_add_rst_altt_tsf, correlation = TRUE)

# Compute odds ratios
exp(fixef(glmer_add_rst_altt_tsf))

# Compute confidence intervals
exp(confint(glmer_add_rst_altt_tsf, method = "Wald", parm = "beta_"))

# Compute estimated marginal means for tough_subject_form
emm_add_rst_altt_tsf <- emmeans(
  glmer_add_rst_altt_tsf,
  ~ tough_subject_form,
  type = "response"
)

# Display the estimated marginal means
emm_add_rst_altt_tsf

# Compute pairwise comparisons between factor levels
pairs(emm_add_rst_altt_tsf)


# ==============================================================================
# END OF SCRIPT
# ==============================================================================

# Session information for reproducibility
sessionInfo()


# ==============================================================================
# BIBLIOGRAPHY
# ==============================================================================

print(citation(), bibtex = TRUE)
print(citation("ggplot2"), bibtex = TRUE)
print(citation("ggthemes"), bibtex = TRUE)
print(citation("viridis"), bibtex = TRUE)
print(citation("lme4"), bibtex = TRUE)
print(citation("emmeans"), bibtex = TRUE)
print(citation("rcompanion"), bibtex = TRUE)
print(citation("car"), bibtex = TRUE)
print(citation("ggeffects"), bibtex = TRUE)

