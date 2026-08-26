## Code for: Study 1

# 1. Packages ------------------------------------------------------------------
lapply(c("tidyverse", "psych", "pairwise", "patchwork", "rcartocolor",
         "shadowtext"), library, character.only=T)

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
  mutate(across(starts_with("AV"), ~ replace(.x, .x %in% c(-9, -1), NA))) %>%
  filter(!if_all(starts_with("AV"), is.na)) %>%
  # Combine Randomisierung (A/B) in row names for later GRM
  unite("ID", SERIAL, QUESTNNR, sep = "_", remove = TRUE) %>%
  column_to_rownames(var = "ID")

data_derek_5 <- data_derek %>%
  # Rekodierung mit Erwartung
  mutate(
    # Erwartung 5
    across(c(AV06_01:AV06_03, AV07_01:AV07_03, AV08_03:AV08_05),
           ~ recode(.x, `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4)),
    # Erwartung 3
    across(c(AV06_04, AV07_05:AV07_08, AV08_06:AV08_08),
           ~ recode(.x, `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0)),
    # Erwartung 1
    across(c(AV06_05:AV06_08, AV07_09:AV07_12, AV08_09:AV08_12),
           ~ recode(.x, `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0)))

data_derek_3 <- data_derek_5 %>%
  # Zusammenfassung der 5 Kategorien zu 3 Kategorien
  # Items mit mittlerer Erwartung besitzen bereits 3 Kategorien
  mutate(across(-c(AV06_04, AV07_05:AV07_08, AV08_06:AV08_08),
                ~ recode(.x, `0` = 0, `1` = 0, `2` = 1, `3` = 1, `4` = 2)))

data_derek_2 <- data_derek_3 %>%
  # Erwartete Antwort = 1, alle anderen Antworten = 0
  mutate(across(everything(), ~ recode(.x, `0` = 0, `1` = 0, `2` = 1)))

## 4.2 Case Janina ----  

data_janina <- data_raw %>% 
  select(SERIAL, QUESTNNR, starts_with("LS"), -LS43_11) %>%
  filter(QUESTNNR != "main") %>%
  mutate(across(starts_with("LS"), ~ replace(.x, .x %in% c(-9, -1), NA))) %>%
  filter(!if_all(starts_with("LS"), is.na)) %>%
  # Combine Randomisierung (A/B) in row names for later GRM
  unite("ID", SERIAL, QUESTNNR, sep = "_", remove = TRUE) %>%
  column_to_rownames(var = "ID")

data_janina_5 <- data_janina %>%
  mutate(
    # Erwartung 5
    across(c(LS41_01:LS41_03, LS42_03:LS42_05, LS43_01:LS43_03),
           ~ recode(.x, `1` = 0, `2` = 1, `3` = 2, `4` = 3, `5` = 4)),
    # Erwartung 3
    across(c(LS41_04, LS42_06:LS42_08, LS43_04:LS43_07),
           ~ recode(.x, `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0)),
    # Erwartung 1
    across(c(LS41_05:LS41_08, LS42_09:LS42_12, LS43_08:LS43_12),
           ~ recode(.x, `1` = 4, `2` = 3, `3` = 2, `4` = 1, `5` = 0)))

data_janina_3 <- data_janina_5 %>%
  # Zusammenfassung der 5 Kategorien zu 3 Kategorien
  # Items mit mittlerer Erwartung besitzen bereits 3 Kategorien
  mutate(across(-c(LS41_04, LS42_06:LS42_08, LS43_04:LS43_07),
                ~ recode(.x, `0` = 0, `1` = 0, `2` = 1, `3` = 1, `4` = 2)))

data_janina_2 <- data_janina_3 %>%
  # Erwartete Antwort = 1, alle anderen Antworten = 0
  mutate(across(everything(), ~ recode(.x, `0` = 0, `1` = 0, `2` = 1)))

## 4.3 Both Cases ----

## Zusammenfügen von Items, die in beiden Fällen nach ähnlichen Regeln
## konstruiert wurden und das gleiche Konstrukt messen sollen.

data_both_5 <- bind_rows(
  Janina = data_janina_5 %>%
    transmute(
      # Interpretation
      Item_int_01 = LS41_01, Item_int_02 = LS41_02, Item_int_03 = LS41_03,
      Item_int_04 = LS41_04, Item_int_05 = LS41_05, Item_int_06 = LS41_06,
      Item_int_07 = LS41_07, Item_int_08 = LS41_08,
      # Förderung
      Item_foe_01 = LS43_01, Item_foe_02 = LS43_02, Item_foe_03 = LS43_03,
      Item_foe_04 = LS43_04, Item_foe_05 = LS43_05, Item_foe_06 = LS43_06,
      Item_foe_07 = LS43_07, Item_foe_08 = LS43_08, Item_foe_09 = LS43_09,
      Item_foe_10 = LS43_10, Item_foe_11 = LS43_12,
      # Weiteres Vorgehen 
      Item_vor_01 = LS42_03, Item_vor_02 = LS42_04, Item_vor_03 = LS42_05,
      Item_vor_04 = LS42_06, Item_vor_05 = LS42_07, Item_vor_06 = LS42_08,
      Item_vor_07 = LS42_09, Item_vor_08 = LS42_10, Item_vor_09 = LS42_11,
      Item_vor_10 = LS42_12),
  
  Derek = data_derek_5 %>%
    transmute(
      # Interpretation 
      Item_int_01 = AV06_01, Item_int_02 = AV06_02, Item_int_03 = AV06_03,
      Item_int_04 = AV06_04, Item_int_05 = AV06_05, Item_int_06 = AV06_06,
      Item_int_07 = AV06_07, Item_int_08 = AV06_08,
      # Förderung 
      Item_foe_01 = AV07_01, Item_foe_02 = AV07_02, Item_foe_03 = AV07_03,
      Item_foe_04 = AV07_08, Item_foe_05 = AV07_05, Item_foe_06 = AV07_06,
      Item_foe_07 = AV07_07, Item_foe_08 = AV07_10, Item_foe_09 = AV07_11,
      Item_foe_10 = AV07_12, Item_foe_11 = AV07_09,
      
      # Weiteres Vorgehen
      Item_vor_01 = AV08_03, Item_vor_02 = AV08_04, Item_vor_03 = AV08_05,
      Item_vor_04 = AV08_06, Item_vor_05 = AV08_07, Item_vor_06 = AV08_08,
      Item_vor_07 = AV08_09, Item_vor_08 = AV08_10, Item_vor_09 = AV08_11,
      Item_vor_10 = AV08_12),
  .id = "Fall")

data_both_3 <- data_both_5 %>%
  # Items mit mittlerer Erwartung besitzen bereits 3 Kategorien
  mutate(across(-c(Fall, Item_int_04, Item_foe_04:Item_foe_07,
                   Item_vor_04:Item_vor_06),
    ~ recode(.x, `0` = 0, `1` = 0, `2` = 1, `3` = 1, `4` = 2)))

data_both_2 <- data_both_3 %>%
  # Erwartete Antwort = 1, alle anderen Antworten = 0
  mutate(across(-Fall, ~ recode(.x, `0` = 0, `1` = 0, `2` = 1)))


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
  select(-AV06_03, -AV06_05, -AV06_06, -AV06_08, -AV07_01, -AV07_02, -AV07_09, 
         -AV07_10, -AV08_03, -AV08_12, -rowname)

# Definieren von Items mit einer mittleren Erwartung (nur 3 Kategorien)
items_derek_m5 <- ifelse(names(data_derek_5C) %in% 
                           c("AV06_04", "AV07_05", "AV07_06", "AV07_07", 
                             "AV07_08", "AV08_06", "AV08_07", "AV08_08"), 3, 5)

grm_derek_5 <- grm(data_derek_5C, m=items_derek_m5, split=GRM_Gruppen_Derek)
plot(grm_derek_5, itemNames = F) 

# Wald Test
summary(pairwise.S(data_derek_5C, m=items_derek_m5, split=GRM_Gruppen_Derek))
# Alle Items unauffällig, kein modebezogenes DIF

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

# Wald Test
summary(pairwise.S(data_derek_3C, m=3, split=GRM_Gruppen_Derek))
# Alle Items unauffällig, kein modebezogenes DIF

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

# Wald-Test
summary(pairwise.S(data_derek_2C, m=2, split=GRM_Gruppen_Derek))
# Alle Items unauffällig, kein modebezogenes DIF

## 5.2: Case Janina ----

GRM_Gruppen_Janina <- rownames(data_janina) %>% 
  str_sub(start = -1, end = -1) %>%
  factor(levels = c("A", "B"))

### 5.2.1 Five-Point-Model ----

# Check for item categories in each group and item

data_janina_5B <- data_janina_5 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_sub(string = rowname, start = -1, end = -1))

ftab(data_janina_5B %>% filter(rowname == "A"))
ftab(data_janina_5B %>% filter(rowname == "B"))

# Some items do not have category 0 in one group, so they are deleted.
data_janina_5C <- data_janina_5B %>%
  select(-LS41_01, -LS41_02, -LS41_06, -LS41_08, -LS43_02, -LS43_03, -LS43_08, 
         -LS43_12, -LS42_03, -LS42_05, -rowname)

# Definieren von Items mit einer mittleren Erwartung (nur 3 Kategorien)
items_janina_m5 <- ifelse(names(data_janina_5C) %in%
                            c("LS41_04", "LS42_06", "LS42_07", "LS42_08",
                              "LS43_04", "LS43_05", "LS43_06", "LS43_07"), 3, 5)

grm_janina_5 <- grm(data_janina_5C, m=items_janina_m5, split=GRM_Gruppen_Janina)
plot(grm_janina_5, itemNames = F) # Kein Mode Effekt im GRM

# Wald-Test und Holm-Korrektur
wald_janina_5 <- summary(
  pairwise.S(data_janina_5C, m=items_janina_m5, split=GRM_Gruppen_Janina))

holm_janina_5 <- wald_janina_5 %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))
# Ein Item ist nach Holm-Korrektur auffällig: LS41_03

### 5.2.2 Three-Point-Model ----

# Check for item categories in each group and item

data_janina_3B <- data_janina_3 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_sub(string = rowname, start = -1, end = -1))

ftab(data_janina_3B %>% filter(rowname == "A"))
ftab(data_janina_3B %>% filter(rowname == "B"))

# One item does not have category 0 in one group, so it is deleted.
data_janina_3C <- data_janina_3B %>% select(-LS41_02, -rowname)

grm_janina_3 <- grm(data_janina_3C, m=3, split=GRM_Gruppen_Janina)
plot(grm_janina_3, itemNames = F) # Kein Mode Effekt im GRM

# Wald-Test und Holm-Korrektur
wald_janina_3 <- summary(
  pairwise.S(data_janina_3C, m=3, split=GRM_Gruppen_Janina))
wald_janina_3

holm_janina_3 <- wald_janina_3 %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))
# Vier Items waren auffällig, aber nach Holm Korrektur nicht mehr.

### 5.2.3 Rasch-Model ----

# Check for item categories in each group and item

data_janina_2B <- data_janina_2 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_sub(string = rowname, start = -1, end = -1))

ftab(data_janina_2B %>% filter(rowname == "A"))
ftab(data_janina_2B %>% filter(rowname == "B"))

# All items are okay!
data_janina_2C <- data_janina_2B %>% select(-rowname)

grm_janina_2 <- grm(data_janina_2C, m=2, split=GRM_Gruppen_Janina)
plot(grm_janina_2, itemNames = F) # Kein Mode Effekt im GRM

# Wald Test und Holm Korrektur
wald_janina_2 <- summary(
  pairwise.S(data_janina_2C, m=2, split=GRM_Gruppen_Janina))
wald_janina_2

holm_janina_2 <- wald_janina_2 %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))
# Nach Holm-Korrektur ist kein Item mehr auffällig.

## 5.3 Both Cases ----

GRM_Gruppen_both_Fall <- data_both_5$Fall %>% 
  factor(levels = c("Derek", "Janina"))

GRM_Gruppen_both_Mode <- rownames(data_both_5) %>% 
  str_extract("[[:alpha:]](?=[^[:alpha:]]*$)") %>%
  factor(levels = c("A", "B"))

### 5.2.1 Five-Point-Model ----

# Check for item categories in each group and item

data_both_5B <- data_both_5 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_extract(rowname, "[[:alpha:]](?=[^[:alpha:]]*$)"))

ftab(data_both_5B %>% filter(rowname == "A"))
ftab(data_both_5B %>% filter(rowname == "B"))
ftab(data_both_5B %>% filter(Fall == "Derek"))
ftab(data_both_5B %>% filter(Fall == "Janina"))

# All items okay!

data_both_5C <- data_both_5B %>% select(-rowname, -Fall)

# Definieren von Items mit einer mittleren Erwartung (nur 3 Kategorien)
items_both_m5 <- ifelse(
  names(data_both_5C) %in%
    c("Item_int_04", "Item_foe_04", "Item_foe_05", "Item_foe_06", "Item_foe_07",
      "Item_vor_04", "Item_vor_05", "Item_vor_06"), 3, 5)

grm_both_5_Mode <- grm(data_both_5C,m=items_both_m5,split=GRM_Gruppen_both_Mode)
plot(grm_both_5_Mode, itemNames = T) 

grm_both_5_Fall <- grm(data_both_5C,m=items_both_m5,split=GRM_Gruppen_both_Fall)
plot(grm_both_5_Fall, itemNames = T)

# In beiden GRMs sind gewisse Items auffällig, daher Test mit Wald Test:

# Wald-Test und Holm-Korrektur
wald_both_5_Mode <- summary(
  pairwise.S(data_both_5C, m=items_both_m5, split=GRM_Gruppen_both_Mode))
wald_both_5_Fall <- summary(
  pairwise.S(data_both_5C, m=items_both_m5, split=GRM_Gruppen_both_Fall))

wald_both_5_Mode
wald_both_5_Fall

holm_both_5_Mode <- wald_both_5_Mode %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

holm_both_5_Fall <- wald_both_5_Fall %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

# Nach Holm Korrektur sind keine Items in Fall auffällig.
# Nach Holm Korrektur ist ein Item in Mode auffällig: Item_int_06 

### 5.2.2 Three-Point-Model ----

# Check for item categories in each group and item

data_both_3B <- data_both_3 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_extract(rowname, "[[:alpha:]](?=[^[:alpha:]]*$)"))

ftab(data_both_3B %>% filter(rowname == "A"))
ftab(data_both_3B %>% filter(rowname == "B"))
ftab(data_both_3B %>% filter(Fall == "Derek"))
ftab(data_both_3B %>% filter(Fall == "Janina"))

# All items okay!

data_both_3C <- data_both_3B %>% select(-rowname, -Fall)

grm_both_3_Mode <- grm(data_both_3C, m=3, split=GRM_Gruppen_both_Mode)
plot(grm_both_3_Mode, itemNames = F) 

grm_both_3_Fall <- grm(data_both_3C, m=3, split=GRM_Gruppen_both_Fall)
plot(grm_both_3_Fall, itemNames = F) 

# Test mit Wald-Test:

# Wald-Test und Holm-Korrektur
wald_both_3_Mode <- summary(
  pairwise.S(data_both_3C, m=3, split=GRM_Gruppen_both_Mode))
wald_both_3_Fall <- summary(
  pairwise.S(data_both_3C, m=3, split=GRM_Gruppen_both_Fall))

wald_both_3_Mode
wald_both_3_Fall

holm_both_3_Mode <- wald_both_3_Mode %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

holm_both_3_Fall <- wald_both_3_Fall %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

# Nach Holm Korrektur ist ein Item in Fall auffällig: Item_int_02
# Nach Holm Korrektur sind keine Items in Mode auffällig.

### 5.2.3 Rasch-Model ----

# Check for item categories in each group and item

data_both_2B <- data_both_2 %>% # Create group variable
  rownames_to_column() %>% 
  mutate(rowname = str_extract(rowname, "[[:alpha:]](?=[^[:alpha:]]*$)"))

ftab(data_both_2B %>% filter(rowname == "A"))
ftab(data_both_2B %>% filter(rowname == "B"))
ftab(data_both_2B %>% filter(Fall == "Derek"))
ftab(data_both_2B %>% filter(Fall == "Janina"))

# All items okay!

data_both_2C <- data_both_2B %>% select(-rowname, -Fall)

grm_both_2_Mode <- grm(data_both_2C, m=2, split=GRM_Gruppen_both_Mode)
plot(grm_both_2_Mode, itemNames = F) 

grm_both_2_Fall <- grm(data_both_2C, m=2, split=GRM_Gruppen_both_Fall)
plot(grm_both_2_Fall, itemNames = F) 

# Manche Items sind auffällig. Daher Test mit Wald-Test:

# Wald-Test und Holm-Korrektur
wald_both_2_Mode <- summary(
  pairwise.S(data_both_2C, m=2, split=GRM_Gruppen_both_Mode))
wald_both_2_Fall <- summary(
  pairwise.S(data_both_2C, m=2, split=GRM_Gruppen_both_Fall))

wald_both_2_Mode
wald_both_2_Fall

holm_both_2_Mode <- wald_both_2_Mode %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

holm_both_2_Fall <- wald_both_2_Fall %>% 
  as.data.frame() %>% rownames_to_column("Item") %>%
  pivot_longer(cols = contains("p-value"), names_to = "Schwelle",
               names_pattern = "(\\d+) p-value", values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

# Nach Holm Korrektur sind zwei Items in Fall auffällig:
#                          Int_02, Vor_08
# Nach Holm Korrektur sind keine Items in Mode auffällig.

# 6. Data Analysis 2: IRT Modeling ---------------------------------------------

# Remove non-needed objects for better overview
rm(data_both_2, data_both_2B, data_both_3, data_both_3B, data_both_5, 
   data_both_5B, data_derek, data_derek_2, data_derek_2B,
   data_derek_3, data_derek_3B, data_derek_5, data_derek_5B, data_janina,
   data_janina_2, data_janina_2B, data_janina_3, data_janina_3B, 
   data_janina_5, data_janina_5B, data_raw_A, data_raw_B, grm_both_2_Fall,
   grm_both_2_Mode, grm_both_3_Fall, grm_both_3_Mode, grm_both_5_Fall, 
   grm_both_5_Mode, grm_derek_2, grm_derek_3, grm_derek_5, grm_janina_2,
   grm_janina_3, grm_janina_5, holm_both_5_Mode, holm_both_5_Fall, 
   holm_both_3_Mode, holm_both_3_Fall, holm_both_2_Mode, holm_both_2_Fall,
   holm_janina_5, holm_janina_3, holm_janina_2, wald_janina_5, wald_janina_3,
   wald_janina_2, wald_both_5_Mode, wald_both_5_Fall, wald_both_3_Mode, 
   wald_both_3_Fall, wald_both_2_Mode, wald_both_2_Fall)

## Ziel: Ersten Überblick über die Daten und einen allgemeinen IRT-Fit bekommen
## damit man in Study 2 den Item-Pool verbessern kann.

## 6.1 Case Derek ----

### 6.1.1 Item parameters ----
pair_derek_A <- pair(daten = data_derek_5C, m = items_derek_m5) # 5-point-likert
pair_derek_B <- pair(daten = data_derek_3C, m = 3) # 3-point-likert
pair_derek_C <- pair(daten = data_derek_2C, m = 2) # binary

summary(pair_derek_A) # Viele Items bei Schwelle 3 auffällig
summary(pair_derek_B) # Sigma passen
summary(pair_derek_C) # Sigma passen

plot(pair_derek_A) # Schwellen passen bei diversen Items nicht (v.a. Schwelle 3)
plot(pair_derek_B) # Schwellen passen
plot(pair_derek_C) # Sigma breit verteilt

### 6.1.2 Person parameter ----
pers_derek_A <- pers(pair_derek_A)
pers_derek_B <- pers(pair_derek_B)
pers_derek_C <- pers(pair_derek_C)

plot(pers_derek_A) # Logits auffällig
plot(pers_derek_B)
plot(pers_derek_C)

### 6.1.3 Itemfit ----
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_derek_A <- as.data.frame(summary(pairwise.item.fit(pers_derek_A)))
# AV06_07: zu hoher Outfit
fit_derek_B <- as.data.frame(summary(pairwise.item.fit(pers_derek_B))) # Passt
fit_derek_C <- as.data.frame(summary(pairwise.item.fit(pers_derek_C)))

### 6.1.4 Reliabilität ----
summary(pairwise.SepRel(pers_derek_A)) # Messfehler
summary(pairwise.SepRel(pers_derek_B)) # .51
summary(pairwise.SepRel(pers_derek_C)) # .70

### 6.1.5 Andersen-Test Median Split ----
andersentest.pers(pers_derek_A, split = "median") # ***
andersentest.pers(pers_derek_B, split = "median")
andersentest.pers(pers_derek_C, split = "median") # *** 

## 6.2 Case Janina ----

### 6.2.1 Item parameters ----
pair_janina_A <- pair(daten = data_janina_5C, m = items_janina_m5) # 5-point-likert
pair_janina_B <- pair(daten = data_janina_3C %>%
                        select(-LS43_12), m = 3) # 3-point-likert
pair_janina_C <- pair(daten = data_janina_2C, m = 2) # binary

summary(pair_janina_A) # Viele Items bei Schwelle 3 auffällig
summary(pair_janina_B) # Sigma passen
summary(pair_janina_C) # Sigma passen

plot(pair_janina_A) # Schwellen passen bei diversen Items nicht (v.a. Schwelle 3)
plot(pair_janina_B) # Schwellen passen, nur bei LS43_12 nicht --> raus
plot(pair_janina_C) # Sigma breit verteilt

### 6.2.2 Person parameter ----
pers_janina_A <- pers(pair_janina_A)
pers_janina_B <- pers(pair_janina_B)
pers_janina_C <- pers(pair_janina_C)

plot(pers_janina_A) # Logits auffällig
plot(pers_janina_B)
plot(pers_janina_C)

### 6.2.3 Itemfit ----
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_janina_A <- as.data.frame(summary(pairwise.item.fit(pers_janina_A)))
# Diverse Items zu hoher Outfit und zu hoher Infit
fit_janina_B <- as.data.frame(summary(pairwise.item.fit(pers_janina_B))) 
fit_janina_C <- as.data.frame(summary(pairwise.item.fit(pers_janina_C)))
# Diverse Items zu niedriger und hoher Infit und Outfit

### 6.2.4 Reliabilität ----
summary(pairwise.SepRel(pers_janina_A)) # Messfehler
summary(pairwise.SepRel(pers_janina_B)) # .65
summary(pairwise.SepRel(pers_janina_C)) # .74

### 6.2.5 Andersen-Test Median Split ----
andersentest.pers(pers_janina_A, split = "median") # ***
andersentest.pers(pers_janina_B, split = "median")
andersentest.pers(pers_janina_C, split = "median") # *** 

## 6.3 Both Cases ----

### 6.2.1 Item parameters ----
pair_both_A <- pair(daten = data_both_5C, m = items_both_m5) # 5-point-likert
pair_both_B <- pair(daten = data_both_3C %>% 
                      select(-Item_foe_11), m = 3) # 3-point-likert
pair_both_C <- pair(daten = data_both_2C %>% 
                      select(-Item_foe_11), m = 2) # binary

summary(pair_both_A) # Viele Items bei Schwelle 3 auffällig
summary(pair_both_B) # Sigma passen
summary(pair_both_C) # Sigma passen

plot(pair_both_A) # Schwellen passen bei diversen Items nicht (v.a. Schwelle 3)
plot(pair_both_B) # Schwellen passen, nur bei Item_foe_11 --> raus
plot(pair_both_C) # Sigma breit verteilt

### 6.2.2 Person parameter ----
pers_both_A <- pers(pair_both_A)
pers_both_B <- pers(pair_both_B)
pers_both_C <- pers(pair_both_C)

plot(pers_both_A) # Logits auffällig
plot(pers_both_B)
plot(pers_both_C)

### 6.2.3 Itemfit ----
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_both_A <- as.data.frame(summary(pairwise.item.fit(pers_both_A)))
# Item_foe_11 zu niedriger Outfit
fit_both_B <- as.data.frame(summary(pairwise.item.fit(pers_both_B))) 
# Passt
fit_both_C <- as.data.frame(summary(pairwise.item.fit(pers_both_C)))
# Item_foe_11 zu niedriger Outfit --> Raus
# Manche Items zu hohen Outfit, aber Infit passt

### 6.2.4 Reliabilität ----
summary(pairwise.SepRel(pers_both_A)) # Messfehler
summary(pairwise.SepRel(pers_both_B)) # .59
summary(pairwise.SepRel(pers_both_C)) # .69

### 6.2.5 Andersen-Test Median Split ----
andersentest.pers(pers_both_A, split = "median") 
andersentest.pers(pers_both_B, split = "median") # ***
andersentest.pers(pers_both_C, split = "median") # *** 

# 7. Save Data -----------------------------------------------------------------

write.csv(data_both_2C, "Data/data_both_2C.csv")
write.csv(data_both_3C, "Data/data_both_3C.csv")
write.csv(data_both_5C, "Data/data_both_5C.csv")

write.csv(data_derek_2C, "Data/data_derek_2C.csv")
write.csv(data_derek_3C, "Data/data_derek_3C.csv")
write.csv(data_derek_5C, "Data/data_derek_5C.csv")

write.csv(data_janina_2C, "Data/data_janina_2C.csv")
write.csv(data_janina_3C, "Data/data_janina_3C.csv")
write.csv(data_janina_5C, "Data/data_janina_5C.csv")

# 8. Threshold-Maps ------------------------------------------------------------

## 8.1 PCM with Five Categories

a <- data.frame(pair_both_A$threshold) %>% 
  rownames_to_column("item_ID") %>%
  pivot_longer(cols=c(X1, X2, X3, X4), names_to="threshold", values_to="IP") %>%
  mutate(scale = case_when(str_starts(item_ID, "Item_int") ~ "interpretation",
                           str_starts(item_ID, "Item_foe") ~ "planning",
                           str_starts(item_ID, "Item_vor") ~ "action")) %>%
  mutate(scale = factor(scale, 
                        levels = c("interpretation", "planning", "action"))) %>%
  mutate(item_nr = match(item_ID, unique(item_ID))) %>%
  mutate(threshold = str_sub(threshold, start = 2)) %>%
  na.omit()

plot <- ggplot() +
  geom_line(data=a, aes(x = IP, y = item_nr, group=item_nr)) +
  geom_point(data=a, aes(x = IP, y = item_nr), 
             shape = 21, size = 4.5, fill = "white", color="white") +
  geom_text(data=a, aes(x = IP, item_nr, label = threshold), size = 3) +
  scale_y_continuous(labels = NULL, breaks = NULL, 
                     expand = expansion(mult = c(0.03, 0.03))) +
  labs(y = "items", x = "item parameter") +
  scale_fill_carto_d(palette = "Safe") +
  theme_bw()
plot

ggsave("figure0.png", plot, width = 17, height=12, units=c("cm"))

## 8.2 PCM with Three Categories

a <- data.frame(pair_both_B$threshold) %>% 
  rownames_to_column("item_ID") %>%
  pivot_longer(cols = c(X1, X2), names_to = "threshold", values_to = "IP") %>%
  mutate(scale = case_when(str_starts(item_ID, "Item_int") ~ "interpretation",
                           str_starts(item_ID, "Item_foe") ~ "planning",
                           str_starts(item_ID, "Item_vor") ~ "action")) %>%
  mutate(scale = factor(scale, 
                        levels = c("interpretation", "planning", "action"))) %>%
  mutate(item_nr = match(item_ID, unique(item_ID))) %>%
  mutate(threshold = str_sub(threshold, start = 2))

plot <- ggplot() +
  geom_line(data=a, aes(x = IP, y = item_nr, group=item_nr)) +
  geom_point(data=a, aes(x = IP, y = item_nr), 
             shape = 21, size = 4.5, fill = "white", color="white") +
  geom_text(data=a, aes(x = IP, item_nr, label = threshold), size = 3) +
  scale_y_continuous(labels = NULL, breaks = NULL, 
                     expand = expansion(mult = c(0.03, 0.03))) +
  labs(y = "items", x = "item parameter") +
  scale_fill_carto_d(palette = "Safe") +
  theme_bw()
  
plot

ggsave("figure1.png", plot, width = 17, height=12, units=c("cm"))

