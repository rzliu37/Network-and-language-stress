#clean data & environment
rm(list = ls(all = TRUE))
suppressWarnings(
  if (!is.null(names(sessionInfo()$otherPkgs))) {
    invisible(lapply(
      paste0('package:', names(sessionInfo()$otherPkgs)),
      detach,
      character.only = TRUE,
      unload = TRUE
    ))}
)
graphics.off()

#set the working directory
setwd("D:/Dropbox/####000UF Research/MEGA/Analysis_2026")

#library (might be used later)
library(readxl)
library(tidyverse)
library(ggplot2)
library(igraph)
library(dplyr)
library(car)
library(broom)
library(writexl)

#MAKE EGO DATA READY---------------------------------------
#read ego data 
#it has multiple sheets
file_ego <- "RAW/ego-level-data-02-20-2022.xlsx"
sheets_ego <- excel_sheets(file_ego)
#combine sheets into one table, name it as egoraw
egoraw <- bind_rows(
  lapply(sheets_ego, function(s) {
    read_excel(file_ego, sheet = s, col_types = "text")
  }),
  .id = "sheet"
)
#Original Ego ID is a combination of survey info + egoID
egoraw <- egoraw %>%
  rename(egoID = battery)#lower case is the only egoID
egoraw <- egoraw %>%
  relocate(egoID, .before = 1)#make it first column




####++++++++++social stress ==============
egodata <- egoraw %>%
  mutate(across(ends_with("_occurred"), ~ as.numeric(.))) %>%
  mutate(across(ends_with("_stressful"), ~ as.numeric(.)))

egodata <- egodata %>%
  mutate(
    #SOCIAL STRESS
    #around people who speak S/E 
    s_ss1  = ifelse(`4.10.1.1_MASI1_occurred` == 1, `4.10.2.1_MASI1_stressful`,  0),
    e_ss1 = ifelse(`4.10.1.2_MASI1A_occurred` == 1, `4.10.2.2_MASI1A_stressful`, 0),
    #treat unfairly
    s_ss2  = ifelse(`4.10.1.7_MASI4_occurred`== 1, `4.10.2.7_MASI4_stressful`,  0),
    e_ss2 = ifelse(`4.10.1.8_MASI4A_occurred` == 1, `4.10.2.8_MASI4A_stressful`, 0),
    #assume speak
    s_ss3  = ifelse(`4.10.1.9_MASI5_occurred`== 1, `4.10.2.9_MASI5_stressful`,  0),
    e_ss3 = ifelse(`4.10.1.10_MASI5A_occurred` == 1, `4.10.2.10_MASI5A_stressful`, 0),
    #discrimination
    s_ss4  = ifelse(`4.10.1.11_MASI6_occurred`== 1, `4.10.2.11_MASI6_stressful`,  0),
    e_ss4 = ifelse(`4.10.1.12_MASI6A_occurred` == 1, `4.10.2.12_MASI6A_stressful`, 0),
    #pressure to learn
    s_ss5  = ifelse(`4.10.1.3_MASI2_occurred`== 1, `4.10.2.3_MASI2_stressful`,  0),
    e_ss5 = ifelse(`4.10.1.4_MASI2A_occurred` == 1, `4.10.2.4_MASI2A_stressful`, 0),
    #understand 
    s_ss6  = ifelse(`4.10.1.5_MASI3_occurred`== 1, `4.10.2.5_MASI3_stressful`,  0),
    e_ss6 = ifelse(`4.10.1.6_MASI3A_occurred` == 1, `4.10.2.6_MASI3A_stressful`, 0)
  )

egodata <- egodata %>%
  mutate(
    # SUM scores
    s_stress_sum = rowSums(across(s_ss1:s_ss6)),
    e_stress_sum = rowSums(across(e_ss1:e_ss6)),
    total_stress_sum = s_stress_sum + e_stress_sum,
    # MEAN scores
    s_stress_mean = rowMeans(across(s_ss1:s_ss6)),
    e_stress_mean = rowMeans(across(e_ss1:e_ss6)),
    total_stress_mean = (s_stress_mean + e_stress_mean) / 2
  )


egodata$agey<-as.numeric(egodata$`1.1_age_ego`)
egodata$age<-2022-egodata$agey
egodata <- egodata %>%
  mutate(
    gender = factor(
      `1.2_gender`,
      levels = c(1, 2, 3),
      labels = c("male", "female", "nonbinary")
    )
  )

#save egoraw for analysis script 
egoraw1 <- egoraw %>%
  select(1:3, 13:20, 71:94)
write_xlsx(egoraw1, "egoraw.xlsx")


#MAKE ALTER ATTRI READY------------------------------------------
#alter attributes table(seems a combination of ego and alter attri)
file_alter <- "RAW/ego-alter-data-02-20-2022.xlsx"
sheets_alter <- excel_sheets(file_alter)

alterraw <- bind_rows(
  lapply(sheets_alter, function(s) {
    read_excel(file_alter, sheet = s, col_types = "text")
  }),
  .id = "sheet"
)
#lower case egoID is the real ID
alterraw$egoID <- egoraw$egoID[match(alterraw$EgoID, egoraw$EgoID)]
#make it first column
alterraw <- alterraw %>%
  relocate(egoID, .before = 1)
#AID is alter ID
#alter ID is a comb of egoID with alter number
alterraw$AID <- paste(alterraw$egoID, alterraw$`Alter Number`, sep = "_")
alterraw <- alterraw %>%
  relocate(AID, .after = 1)

nl_table <- alterraw %>%
  dplyr::filter(`2.1_native_languages` == 1) %>%
  dplyr::select(
    egoID,
    `Alter Name`,
    `2.1_native_languages`,
    `2.2_native_years`
  )
length(unique(nl_table$egoID))
# Number of unique participants reporting English
nl_table %>%
  filter(tolower(`Alter Name`) == "english") %>%
  summarise(n = n_distinct(egoID))

nl_table %>%
  filter(tolower(`Alter Name`) == "spanish") %>%
  summarise(n = n_distinct(egoID))

# articipants reporting BOTH English and Spanish
bothl <- intersect(
  nl_table %>%
    filter(tolower(`Alter Name`) == "english") %>%
    pull(egoID) %>%
    unique(),
  
  nl_table %>%
    filter(tolower(`Alter Name`) == "spanish") %>%
    pull(egoID) %>%
    unique()
)

length(bothl)

34/51


native_years <- nl_table %>%
  filter(`2.1_native_languages` == 1) %>%
  filter(tolower(`Alter Name`) %in% c("english", "spanish")) %>%
  select(egoID, `Alter Name`, `2.2_native_years`) %>%
  mutate(
    language = tolower(`Alter Name`)
  ) %>%
  select(-`Alter Name`) %>%
  pivot_wider(
    names_from = language,
    values_from = `2.2_native_years`,
    names_glue = "{language}_native_years"
  )
native_years <- native_years %>%
  mutate(
    english_native_years = as.numeric(english_native_years),
    spanish_native_years = as.numeric(spanish_native_years)
  )
native_years %>%
  summarise(
    mean_english = mean(english_native_years, na.rm = TRUE),
    sd_english = sd(english_native_years, na.rm = TRUE),
    mean_spanish = mean(spanish_native_years, na.rm = TRUE),
    sd_spanish = sd(spanish_native_years, na.rm = TRUE)
  )
write_xlsx(native_years, "native_years.xlsx")
write_xlsx(nl_table, "nl_table.xlsx")

#make the alterraw data ready 
alterraw1 <- alterraw %>%
  select(1:5, 16:23, 74:105, 151:178)
write_xlsx(alterraw1, "alterraw.xlsx")
#MAKE ALTER-ALTER TIES READY---------------------------------
#AA table 
file_aa <- "RAW/alter-pair-data-02-20-2022.xlsx"
sheets_aa <- excel_sheets(file_aa)
aaraw <- bind_rows(
  lapply(sheets_aa, function(s) {
    read_excel(file_aa, sheet = s, col_types = "text")
  }),
  .id = "sheet"
)
#lower case egoID is the real ID
aaraw$egoID <- egoraw$egoID[match(aaraw$EgoID, egoraw$EgoID)]
#make it first column
aaraw <- aaraw %>%
  relocate(egoID, .before = 1)
#create from and to variables
aaraw$from <- paste(aaraw$egoID, aaraw$`Alter 1 Number`, sep = "_")
aaraw$to <- paste(aaraw$egoID, aaraw$`Alter 2 Number`, sep = "_")
#make these into first several columns-easy to read
aaraw <- aaraw %>%
  relocate(from, .after = 1)
aaraw <- aaraw %>%
  relocate(to, .after = 2)
#early AA ties 
aae<-aaraw %>%
  filter(`7.1_pair_early` > 0) 
aae <- aae %>%
  relocate(`7.1_pair_early`, .after = 3)
#late AA ties 
aal<-aaraw %>%
  filter(`10.1_pair_late` > 0) 
aal <- aal %>%
  relocate(`10.1_pair_late`, .after = 3)


write_xlsx(aae, "aae.xlsx")
write_xlsx(aal, "aal.xlsx")
