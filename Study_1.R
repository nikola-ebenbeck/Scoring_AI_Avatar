## Code for: Study 1

# 1. Packages ------------------------------------------------------------------
lapply(c("tidyverse", "psych", "pairwise", "patchwork"), 
       library, character.only=T)

# 2. Data ----------------------------------------------------------------------

## 2.1 Study 1 ----
data_raw_A <- read.delim(
  "Data/Study_1/data_avatar_studierende_2026-07-23_12-01.csv",
  fileEncoding = "UTF-16LE", header = TRUE) 

data_raw_B <- read.delim(
  "Data/Study_1/data_avatar_dozierende_2026-07-23_12-01.csv",
  fileEncoding = "UTF-16LE", header = TRUE) %>%
  mutate(B103_01 = as.character(B103_01), # Harmonization 
         B106_01 = as.character(B106_01),
         B117_01 = as.character(B117_01))
  
# 3. Data Check ----------------------------------------------------------------

str(data_raw_A)
str(data_raw_B)
head(data_raw_A)
head(data_raw_B)

# 4. Data Cleaning -------------------------------------------------------------

data_raw <- bind_rows(data_raw_A, data_raw_B)

## 4.1 Case Derek ----  
data_derek <- data_raw %>% 
  select(SERIAL, QUESTNNR, starts_with("AV")) %>%
  filter(QUESTNNR != "main") %>%
  mutate(across(starts_with("AV"), ~ na_if(.x, -9))) %>%
  filter(!if_all(starts_with("AV"), is.na)) %>%
  # Combine Randomisierung (A/B) in row names for later GRM
  unite("ID", SERIAL, QUESTNNR, sep = "_", remove = TRUE) %>%
  column_to_rownames(var = "ID")

data_derek_5 <- data_derek %>%
  # Rekodierung mit Erwartung
  mutate(
    # AV06
    AV06_01 = recode(AV06_01, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV06_02 = recode(AV06_02, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV06_03 = recode(AV06_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV06_04 = recode(AV06_04, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV06_05 = recode(AV06_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV06_06 = recode(AV06_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV06_07 = recode(AV06_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV06_08 = recode(AV06_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    
    # AV07
    AV07_01 = recode(AV07_01, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV07_02 = recode(AV07_02, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV07_03 = recode(AV07_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV07_05 = recode(AV07_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV07_06 = recode(AV07_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV07_07 = recode(AV07_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV07_08 = recode(AV07_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV07_09 = recode(AV07_09, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV07_10 = recode(AV07_10, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV07_11 = recode(AV07_11, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV07_12 = recode(AV07_12, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    
    # AV08
    AV08_03 = recode(AV08_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV08_04 = recode(AV08_04, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV08_05 = recode(AV08_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    AV08_06 = recode(AV08_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV08_07 = recode(AV08_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV08_08 = recode(AV08_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV08_09 = recode(AV08_09, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV08_10 = recode(AV08_10, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV08_11 = recode(AV08_11, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    AV08_12 = recode(AV08_12, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0))

data_derek_3 <- data_derek %>%
  # Rekodierung mit Erwartung
  mutate(
    # AV06
    AV06_01 = recode(AV06_01, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV06_02 = recode(AV06_02, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV06_03 = recode(AV06_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV06_04 = recode(AV06_04, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV06_05 = recode(AV06_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV06_06 = recode(AV06_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV06_07 = recode(AV06_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV06_08 = recode(AV06_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    
    # AV07 
    AV07_01 = recode(AV07_01, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV07_02 = recode(AV07_02, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV07_03 = recode(AV07_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV07_05 = recode(AV07_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV07_06 = recode(AV07_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV07_07 = recode(AV07_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV07_08 = recode(AV07_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV07_09 = recode(AV07_09, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV07_10 = recode(AV07_10, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV07_11 = recode(AV07_11, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV07_12 = recode(AV07_12, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    
    # AV08 
    AV08_03 = recode(AV08_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV08_04 = recode(AV08_04, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV08_05 = recode(AV08_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    AV08_06 = recode(AV08_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV08_07 = recode(AV08_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV08_08 = recode(AV08_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    AV08_09 = recode(AV08_09, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV08_10 = recode(AV08_10, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV08_11 = recode(AV08_11, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    AV08_12 = recode(AV08_12, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0)) 
  

data_derek_2 <- data_derek %>%
  # Rekodierung mit Erwartung
  mutate(
    # AV06
    AV06_01 = recode(AV06_01, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV06_02 = recode(AV06_02, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV06_03 = recode(AV06_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV06_04 = recode(AV06_04, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV06_05 = recode(AV06_05, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV06_06 = recode(AV06_06, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV06_07 = recode(AV06_07, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV06_08 = recode(AV06_08, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    
    # AV07 
    AV07_01 = recode(AV07_01, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV07_02 = recode(AV07_02, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV07_03 = recode(AV07_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV07_05 = recode(AV07_05, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV07_06 = recode(AV07_06, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV07_07 = recode(AV07_07, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV07_08 = recode(AV07_08, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV07_09 = recode(AV07_09, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV07_10 = recode(AV07_10, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV07_11 = recode(AV07_11, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV07_12 = recode(AV07_12, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    
    # AV08 
    AV08_03 = recode(AV08_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV08_04 = recode(AV08_04, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV08_05 = recode(AV08_05, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    AV08_06 = recode(AV08_06, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV08_07 = recode(AV08_07, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV08_08 = recode(AV08_08, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    AV08_09 = recode(AV08_09, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV08_10 = recode(AV08_10, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV08_11 = recode(AV08_11, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    AV08_12 = recode(AV08_12, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0))

## 4.2 Case Janina ----  

data_janina <- data_raw %>% 
  select(SERIAL, QUESTNNR, starts_with("LS")) %>%
  filter(QUESTNNR != "main") %>%
  mutate(across(starts_with("LS"), ~ na_if(.x, -9))) %>%
  filter(!if_all(starts_with("LS"), is.na)) %>%
  # Combine Randomisierung (A/B) in row names for later GRM
  unite("ID", SERIAL, QUESTNNR, sep = "_", remove = TRUE) %>%
  column_to_rownames(var = "ID")

data_janina_5 <- data_janina %>%
  # Rekodierung mit Erwartung
  mutate(
    # LS41
    LS41_01 = recode(LS41_01, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS41_02 = recode(LS41_02, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS41_03 = recode(LS41_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS41_04 = recode(LS41_04, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS41_05 = recode(LS41_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS41_06 = recode(LS41_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS41_07 = recode(LS41_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS41_08 = recode(LS41_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    
    # LS42
    LS42_03 = recode(LS42_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS42_04 = recode(LS42_04, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS42_05 = recode(LS42_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS42_06 = recode(LS42_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS42_07 = recode(LS42_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS42_08 = recode(LS42_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS42_09 = recode(LS42_09, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS42_10 = recode(LS42_10, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS42_11 = recode(LS42_11, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS42_12 = recode(LS42_12, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    
    # LS43
    LS43_01 = recode(LS43_01, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS43_02 = recode(LS43_02, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS43_03 = recode(LS43_03, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4),
    LS43_04 = recode(LS43_04, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_05 = recode(LS43_05, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_06 = recode(LS43_06, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_07 = recode(LS43_07, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_08 = recode(LS43_08, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS43_09 = recode(LS43_09, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS43_10 = recode(LS43_10, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS43_11 = recode(LS43_11, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0),
    LS43_12 = recode(LS43_12, `-1` = NA_real_, `-9` = NA_real_,
                     `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0))

data_janina_3 <- data_janina %>%
  # Rekodierung mit Erwartung
  mutate(
    # LS41 
    LS41_01 = recode(LS41_01, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS41_02 = recode(LS41_02, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS41_03 = recode(LS41_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS41_04 = recode(LS41_04, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS41_05 = recode(LS41_05, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS41_06 = recode(LS41_06, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS41_07 = recode(LS41_07, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS41_08 = recode(LS41_08, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    
    # LS42 
    LS42_03 = recode(LS42_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS42_04 = recode(LS42_04, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS42_05 = recode(LS42_05, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS42_06 = recode(LS42_06, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS42_07 = recode(LS42_07, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS42_08 = recode(LS42_08, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS42_09 = recode(LS42_09, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS42_10 = recode(LS42_10, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS42_11 = recode(LS42_11, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS42_12 = recode(LS42_12, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    
    # LS43 
    LS43_01 = recode(LS43_01, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS43_02 = recode(LS43_02, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS43_03 = recode(LS43_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2),
    LS43_04 = recode(LS43_04, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_05 = recode(LS43_05, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_06 = recode(LS43_06, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_07 = recode(LS43_07, `-1` = NA_real_,
                     `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0),
    LS43_08 = recode(LS43_08, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS43_09 = recode(LS43_09, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS43_10 = recode(LS43_10, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS43_11 = recode(LS43_11, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0),
    LS43_12 = recode(LS43_12, `-1` = NA_real_,
                     `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0))

data_janina_2 <- data_janina %>%
  # Rekodierung mit Erwartung
  mutate(
    # LS41
    LS41_01 = recode(LS41_01, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS41_02 = recode(LS41_02, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS41_03 = recode(LS41_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS41_04 = recode(LS41_04, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS41_05 = recode(LS41_05, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS41_06 = recode(LS41_06, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS41_07 = recode(LS41_07, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS41_08 = recode(LS41_08, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    
    # LS42 
    LS42_03 = recode(LS42_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS42_04 = recode(LS42_04, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS42_05 = recode(LS42_05, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS42_06 = recode(LS42_06, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS42_07 = recode(LS42_07, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS42_08 = recode(LS42_08, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS42_09 = recode(LS42_09, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS42_10 = recode(LS42_10, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS42_11 = recode(LS42_11, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS42_12 = recode(LS42_12, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    
    # LS43 
    LS43_01 = recode(LS43_01, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS43_02 = recode(LS43_02, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS43_03 = recode(LS43_03, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 1),
    LS43_04 = recode(LS43_04, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS43_05 = recode(LS43_05, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS43_06 = recode(LS43_06, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS43_07 = recode(LS43_07, `-1` = NA_real_,
                     `1` = 0, `2` = 0, `3` = 1, `4` = 0, `5` = 0),
    LS43_08 = recode(LS43_08, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS43_09 = recode(LS43_09, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS43_10 = recode(LS43_10, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS43_11 = recode(LS43_11, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0),
    LS43_12 = recode(LS43_12, `-1` = NA_real_,
                     `1` = 1, `2` = 0, `3` = 0, `4` = 0, `5` = 0))

## 4.3 Both Cases ----

# 5. Data Analysis 1: Graphical Model Test -------------------------------------

## 5.1: Case Derek ----

GRM_Gruppen_Derek <- rownames(data_derek) %>% 
  str_sub(start = -1, end = -1) %>%
  factor(levels = c("A", "B"))

### 5.1.1 Five-Point-Model ----

# Check for item categories in each group and item

data_derek_5B <- data_derek_5 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_sub(string = rowname, start = -1, end = -1))

ftab(data_derek_5B %>% filter(rowname == "A"))
ftab(data_derek_5B %>% filter(rowname == "B"))

# Some items do not have category 0 in one group, so they are deleted.
data_derek_5C <- data_derek_5B %>%
  select(-AV06_03, -AV06_08, -AV07_01, -AV07_02, -AV07_09, -AV07_10, -AV08_03,
         -AV08_12, -rowname)

# Definieren von Items mit einer mittleren Erwartung (nur 3 Kategorien)
items_derek_m5 <- ifelse(names(data_derek_5C) %in% 
                           c("AV06_05", "AV06_06", "AV07_05", "AV07_06", "AV07_07", 
                             "AV08_06", "AV08_07", "AV08_08"), 3, 5)

grm_derek_5 <- grm(data_derek_5C, m=items_derek_m5, split=GRM_Gruppen_Derek)
plot(grm_derek_5, itemNames = F) # Kein Mode Effekt im GRM
summary(pairwise.S(data_derek_5C, m=items_derek_m5, split=GRM_Gruppen_Derek))
# S-Test: Alle Items unauffällig, kein modebezogenes DIF

### 5.1.2 Three-Point-Model ----

# Check for item categories in each group and item

data_derek_3B <- data_derek_3 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_sub(string = rowname, start = -1, end = -1))

ftab(data_derek_3B %>% filter(rowname == "A"))
ftab(data_derek_3B %>% filter(rowname == "B"))

# One item does not have category 0 in one group, so it is deleted.
data_derek_3C <- data_derek_3B %>% select(-AV07_09, -rowname)

grm_derek_3 <- grm(data_derek_3C, m=3, split=GRM_Gruppen_Derek)
plot(grm_derek_3, itemNames = F) # Kein Mode Effekt im GRM
summary(pairwise.S(data_derek_3C, m=3, split=GRM_Gruppen_Derek))
# S-Test: Alle Items unauffällig, kein modebezogenes DIF

### 5.1.3 Rasch-Model ----

# Check for item categories in each group and item

data_derek_2B <- data_derek_2 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_sub(string = rowname, start = -1, end = -1))

ftab(data_derek_2B %>% filter(rowname == "A"))
ftab(data_derek_2B %>% filter(rowname == "B"))

# All items are okay!
data_derek_2C <- data_derek_2B %>% select(-rowname)

grm_derek_2 <- grm(data_derek_2C, m=2, split=GRM_Gruppen_Derek)
plot(grm_derek_2, itemNames = F) # Kein Mode Effekt im GRM
summary(pairwise.S(data_derek_2C, m=2, split=GRM_Gruppen_Derek))
# S-Test: Alle Items unauffällig, kein modebezogenes DIF



