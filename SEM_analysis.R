library("haven")
library("lavaan")

# Import dataset
eu_df <- read_dta("data/eu_loneliness_survey_eu27.dta")

# Select respondents aged 16–26
youth_df <- subset(eu_df, age >= 16 & age <= 26)

# Selected indicators
all_items <- c(
  "family_meet_face", "friends_meet_face",
  "social_support_a", "social_support_b",
  "social_support_c", "social_support_d",
  "loneliness_ucla_a", "loneliness_ucla_b",
  "loneliness_ucla_c"
)

# Recode missing values
for (v in all_items) {
  youth_df[[v]] <- as.numeric(youth_df[[v]])
  youth_df[[v]][youth_df[[v]] %in% c(998, 999)] <- NA
}

# Sample size
nrow(youth_df)

# Missing values per indicator
colSums(is.na(youth_df[all_items]))

# Number of complete observations
sum(complete.cases(youth_df[all_items]))

# Construct observed social contact measure
youth_df$social_contact <-
  (youth_df$family_meet_face +
     youth_df$friends_meet_face) / 2

summary(youth_df$social_contact)

library("dplyr")
library("psych")

youth_df_selected <- youth_df %>% select(
  ## Face-to-face social contact ##
  social_contact,
  
  ## Perceived social support ##
  social_support_a,
  social_support_b,
  social_support_c,
  social_support_d,
  
  ## Loneliness ##
  loneliness_ucla_a,
  loneliness_ucla_b,
  loneliness_ucla_c
)

descriptive_youth <- as.data.frame(
  psych::describe(youth_df_selected)
)

descriptive_youth <- dplyr::select(
  descriptive_youth,
  n,
  mean,
  sd,
  median,
  min,
  max,
  skew,
  kurtosis
)

descriptive_youth

youth_cor <- cor(
  youth_df_selected,
  use = "pairwise.complete.obs"
)

youth_cor

#Specify measurement model (Social Support)
model_support <- '
  support =~ social_support_a +
             social_support_b +
             social_support_c +
             social_support_d
'

#Estimate the CFA model

fit_support <- cfa(
  model_support,
  data = youth_df,
  ordered = c(
    "social_support_a",
    "social_support_b",
    "social_support_c",
    "social_support_d"
  ),
  estimator = "WLSMV"
)

#Results
summary(
  fit_support,
  standardized = TRUE,
  fit.measures = TRUE
)

#Specify the measurement model (Loneliness)
model_loneliness <- '
  loneliness =~ loneliness_ucla_a +
                loneliness_ucla_b +
                loneliness_ucla_c
'

#Estimate the CFA

fit_loneliness <- cfa(
  model_loneliness,
  data = youth_df,
  ordered = c(
    "loneliness_ucla_a",
    "loneliness_ucla_b",
    "loneliness_ucla_c"
  ),
  estimator = "WLSMV"
)

#Results

summary(
  fit_loneliness,
  standardized = TRUE,
  fit.measures = TRUE
)

#Specify the combined model
model_measurement <- '
  support =~ social_support_a +
             social_support_b +
             social_support_c +
             social_support_d

  loneliness =~ loneliness_ucla_a +
                loneliness_ucla_b +
                loneliness_ucla_c
'

#Estimate
fit_measurement <- cfa(
  model_measurement,
  data = youth_df,
  ordered = c(
    "social_support_a",
    "social_support_b",
    "social_support_c",
    "social_support_d",
    "loneliness_ucla_a",
    "loneliness_ucla_b",
    "loneliness_ucla_c"
  ),
  estimator = "WLSMV"
)

#Results
summary(
  fit_measurement,
  standardized = TRUE,
  fit.measures = TRUE
)

#Specifying the full sem model
model_sem <- '
  # Measurement model

  support =~ social_support_a +
             social_support_b +
             social_support_c +
             social_support_d

  loneliness =~ loneliness_ucla_a +
                loneliness_ucla_b +
                loneliness_ucla_c

  # Structural model

  support ~ social_contact
  loneliness ~ support + social_contact
'
#Estimating 
fit_sem <- sem(
  model_sem,
  data = youth_df,
  ordered = c(
    "social_support_a",
    "social_support_b",
    "social_support_c",
    "social_support_d",
    "loneliness_ucla_a",
    "loneliness_ucla_b",
    "loneliness_ucla_c"
  ),
  estimator = "WLSMV"
)

#Results
summary(
  fit_sem,
  standardized = TRUE,
  fit.measures = TRUE
)

#Specify mediation model
model_mediation <- '
  # Measurement model

  support =~ social_support_a +
             social_support_b +
             social_support_c +
             social_support_d

  loneliness =~ loneliness_ucla_a +
                loneliness_ucla_b +
                loneliness_ucla_c

  # Structural model

  support ~ a*social_contact
  loneliness ~ b*support
  loneliness ~ c*social_contact

  # Defined parameters

  indirect := a*b
  direct := c
  total := c + a*b
'

#Estimate
fit_mediation <- sem(
  model_mediation,
  data = youth_df,
  ordered = c(
    "social_support_a",
    "social_support_b",
    "social_support_c",
    "social_support_d",
    "loneliness_ucla_a",
    "loneliness_ucla_b",
    "loneliness_ucla_c"
  ),
  estimator = "WLSMV"
)

#Results
summary(
  fit_mediation,
  standardized = TRUE,
  fit.measures = TRUE
)

mediation_results <- parameterEstimates(
  fit_mediation,
  standardized = TRUE,
  ci = TRUE
)

mediation_results[mediation_results$op == ":=", ]

# Explained variance
inspect(fit_mediation, "r2")