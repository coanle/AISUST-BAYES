library(haven)
library(dplyr)
library(forcats)
library(mice)

dir.create("results", showWarnings = FALSE)

flash_486 <- read_dta("data/flash_486.dta") %>%
  as.data.frame() %>%
  mutate(across(where(is.labelled), as_factor))

# EU-27 member states
flash_486$country <- droplevels(flash_486$country)
levels(flash_486$country) <- gsub(".*-\\s", "", levels(flash_486$country))
levels(flash_486$country) <- gsub("^ES -", "", levels(flash_486$country))

eu_country <- c("France", "Belgium", "The Netherlands", "Germany", "Italy", "Luxembourg", "Denmark", "Ireland", "Greece",
                "Spain", "Portugal", "Finland", "Sweden", "Austria", "Cyprus (Republic)", "Czech Republic",
                "Estonia", "Hungary", "Latvia", "Lithuania", "Malta", "Poland", "Slovakia", "Slovenia", "Bulgaria", "Romania",
                "Croatia")

flash_486 <- flash_486 %>% filter(country %in% eu_country)
flash_486$country <- droplevels(flash_486$country)

# Sector (NACE sections grouped into six classes)
sector <- droplevels(as.factor(flash_486$nace_a))
levels(sector) <- gsub(".*- ", "", levels(sector))
flash_486$sector_final <- fct_collapse(
  sector,
  "Primary & utilities" = c("Mining and quarrying", "Electricity, gas, steam and air conditioningsupply",
                            "Water supply,sewerage,waste management/remediation activ"),
  "Manufacturing"       = "Manufacturing",
  "Construction"        = "Construction",
  "Trade & hospitality" = c("Wholesale and retail trade, repair of motor vehicles and", "Transportation and storage",
                            "Accommodation and food service activities"),
  "Knowledge services"  = c("Information and communication", "Financial and insurance activities", "Real estate activities",
                            "Professional, scientific and technical activities",
                            "Administrative and support service activities"),
  "Public & social & arts" = c("Education", "Human health and social work activities", "Arts, entertainment and recreation")
)

# "1" if the answer option was mentioned, "0" if not, NA if the respondent answered "don't know" 
mentioned <- function(x, dk = NULL) {
  out <- ifelse(x != "Not mentioned", "1", "0")
  out[dk == "DK/NA"] <- NA
  out
}

nm <- "Not mentioned"
rating <- c("Very poor", "Fairly poor", "Fairly good", "Very good")

new_flash486 <- flash_486 %>%
  mutate(
    RegYr = as.integer(vq1),                         # Q1 year of registration
    Dim   = as.integer(vq2a),                        # Q2 number of employees
    Turn  = as.numeric(vq4a),                        # Q4 annual turnover
    StrategicPlan = mentioned(q7a_1),                # Q7
    Loc = case_when(q8_7 == "DK/NA" ~ NA_character_, # Q8 location
                    q8_1 != nm ~ "1",
                    q8_2 != nm ~ "2",
                    TRUE ~ "3"),
    IndArea = mentioned(q8_4, q8_7),
    CompType = case_when(q9_1 != nm | q9_3 != nm ~ "1",   # Q9 type of company
                         q9_2 != nm ~ "2",
                         q9_11 == "DK/NA" ~ NA_character_,
                         TRUE ~ "3"),
    DigitStrategy = mentioned(q9_8),
    Exp = case_when(q11_9 == "DK/NA" ~ NA_character_,     # Q11 exporting
                    q11_1 == "None, your enterprise only operates in (OUR COUNTRY)" ~ "0",
                    q11_1 == nm ~ "1"),
    Own = case_when(q13_2 == nm & q13_9 != nm ~ "3",      # Q13 ownership
                    q13_1 != nm ~ "1",
                    q13_10 == "DK/NA" ~ NA_character_,
                    TRUE ~ "2"),
    NIGroup = mentioned(q13_3, q13_10),
    FamOwn  = mentioned(q13_7, q13_10),
    RightSkillStaff = as.character(match(q16_5, rating)), # Q16 skilled staff and infrastructure in the area
    Infra           = as.character(match(q16_8, rating)),
    DataAccessProb = case_when(q17_3 != nm ~ "1",         # Q17
                               q17_10 == "DK/NA" ~ NA_character_,
                               TRUE ~ "0"),
    OrgInnov = mentioned(q19_3, q19_3),                   # Q19 innovations
    EnvInnov = mentioned(q19_5, q19_5),
    SocInnov = mentioned(q19_6, q19_6),
    DigiSkills = mentioned(q21_2, q21_2),                 # Q21 lack of skills as a barrier
    Nodigineed = as.numeric(q22 == "Your enterprise does not need to adopt any digital technologies"),
    # Q23: treatment (AI or big data analytics) and other digital technologies
    AIUse = ifelse(q23_9 != nm, NA, ifelse(q23_1 != nm | q23_5 != nm, "1", "0")),
    ODTUse = ifelse(q23_2 != nm | q23_3 != nm | q23_4 != nm | q23_6 != nm | q23_7 != nm, "1",
                    ifelse(q23_9 != nm, NA, "0")),
    # Q24: outcomes
    Recycl    = mentioned(q24_1, q24_10),
    RedNatRes = mentioned(q24_2, q24_10),
    SusEner   = mentioned(q24_3, q24_10),
    DevSus    = mentioned(q24_4, q24_10),
    SustAction = case_when(q25 == "Yes, and it has already been implemented" ~ "1",   # Q25
                           q25 == "Yes, and it is in the process of being implemented" ~ "2",
                           q25 == "No, but it may be considered in the future" ~ "3",
                           q25 == "No, and it will not in the future" ~ "4")
  ) %>%
  select(country, sector_final, RegYr, Dim, Turn, Loc, IndArea, CompType, Exp, Own, NIGroup, FamOwn,
         OrgInnov, EnvInnov, SocInnov, RightSkillStaff, DigiSkills, Infra, DataAccessProb, Nodigineed,
         AIUse, ODTUse, Recycl, RedNatRes, SusEner, DevSus, SustAction, StrategicPlan, DigitStrategy) %>%
  filter(Nodigineed != 1)

# Codes for missing values in the numeric variables
new_flash486$RegYr[new_flash486$RegYr == 9999] <- NA
new_flash486$Dim[new_flash486$Dim == 9999] <- NA
new_flash486$Turn[new_flash486$Turn == 999999999999999] <- NA

# Treatment and outcomes must be observed
new_flash486 <- new_flash486 %>%
  filter(!is.na(AIUse), !is.na(Recycl)) %>%
  mutate(across(-c(RegYr, Dim, Turn), as.factor))

# Sample before imputation as reported in the paper (Flash Eurobarometer 486, ZA7637 v2.0.0)
miss_tab <- data.frame(variable = names(new_flash486),
                       n_missing = colSums(is.na(new_flash486)),
                       pct_missing = round(100 * colMeans(is.na(new_flash486)), 1))
write.csv(miss_tab, "results/missingness.csv", row.names = FALSE)

# Multiple imputation by chained equations
meth <- make.method(new_flash486)
meth[c("RegYr", "Dim", "Turn")] <- "cart"

mice_flash <- futuremice(new_flash486, m = 5, maxit = 20, method = meth, parallelseed = 123, n.core = 5)

png("results/mice_trace.png", width = 10, height = 16, units = "in", res = 200)
print(plot(mice_flash, layout = c(4, 7)))
dev.off()

imp_list <- complete(mice_flash, action = "all")

save(imp_list, file = "data/imp_eurobarometro_def.RData")
