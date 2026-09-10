## Code for: Study 2

# 1. Packages ------------------------------------------------------------------
lapply(c("tidyverse", "psych", "pairwise", "patchwork", "mirt", "rcartocolor"), 
       library, character.only=T)

# 2. Data ----------------------------------------------------------------------
data_raw_A <- read.csv2("Data/Study_2/data_zuerich_likert.csv")
data_raw_B <- read.csv("Data/Study_2/data_Avatar-UA-LMU_2026-01-08.csv")
items_matching <- read.csv("Itemzuordnung_Study2.csv")

# 3. Data Check ----------------------------------------------------------------
str(data_raw_A)
head(data_raw_A)
str(data_raw_B)
head(data_raw_B)

# 4. Data Cleaning -------------------------------------------------------------
items_matching_2 <- items_matching %>% na.omit() %>%
  mutate(Skala = case_when(Skala == "Interpretation" ~ "Int",
                           Skala == "Förderung" ~ "Foe",
                           Skala == "Weiteres Vorgehen" ~ "Vor", T ~ NA)) %>%
  rename(Derek_Augsburg = Derek...R.Skript,
         Janina_Augsburg = Janina...R.Skript,
         Derek_Zuerich = Derek..Codebook,
         Janina_Zuerich = Janina...Codebook) %>%
  mutate(Item_ID = paste0(Skala, 1:12),
         Item_ID_Janina = paste0(Skala, 1:12, "_Janina"),
         Item_ID_Derek = paste0(Skala, 1:12, "_Derek"))

## 4.1 Both Cases without matched items ----

data_cleaned_A <- data_raw_A %>%
  select(starts_with(c("AV", "LS")), -LS44_03, -LS51_04, -LS51_11) %>%
  rename(any_of(setNames(items_matching_2$Janina_Zuerich, 
                         items_matching_2$Item_ID_Janina))) %>%
  rename(any_of(setNames(items_matching_2$Derek_Zuerich, 
                         items_matching_2$Item_ID_Derek))) %>%
  mutate(across(everything(), ~ replace(.x, .x %in% c(-9, -1), NA))) %>%
  filter(!if_all(everything(), is.na))

data_cleaned_B <- data_raw_B %>%
  select(starts_with(c("AD", "AJ")), 
         -AD04_01,-AD06_01,-AD08_01,-AJ04_01,-AJ06_01,-AJ05_13,-AJ08_01) %>%
  rename(any_of(setNames(items_matching_2$Janina_Augsburg, 
                         items_matching_2$Item_ID_Janina))) %>%
  rename(any_of(setNames(items_matching_2$Derek_Augsburg, 
                         items_matching_2$Item_ID_Derek))) %>%
  mutate(across(everything(), ~ replace(.x, .x %in% c(-9, -1), NA))) %>%
  filter(!if_all(everything(), is.na))

data_cleaned <- bind_rows(data_cleaned_A, data_cleaned_B)

## 4.2 Case Derek ----

data_derek <- data_cleaned %>% 
  select(ends_with("Derek")) %>%
  filter(!if_all(everything(), is.na)) %>%
  rename_with(~ str_remove(.x, "_.*$"))

## 4.3 Case Janina ----

data_janina <- data_cleaned %>%
  select(ends_with("Janina")) %>%
  filter(!if_all(everything(), is.na)) %>%
  rename_with(~ str_remove(.x, "_.*$"))

# 5. Data Analysis 1: Scoring --------------------------------------------------

## 5.1 Data Preparation ----

### 5.1.1 Janina ----

data_janina_3 <- data_janina %>%
  mutate(across(c(Int1, Int2, Int3, Int4,  # Erwartung 5
                  Foe1, Foe2, Foe3, Foe4, 
                  Vor1, Vor2, Vor3, Vor4),
      ~ recode(.x, `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2)),
      across(c(Int5, Int6, Int7, Int8,     # Erwartung 3
               Foe5, Foe6, Foe7, Foe8,
               Vor5, Vor6, Vor7, Vor8),
      ~ recode(.x, `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0)),
    across(c(Int9, Int10, Int11, Int12,    # Erwartung 1
             Foe9, Foe10, Foe11, Foe12,
             Vor9, Vor10, Vor11, Vor12),
      ~ recode(.x, `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0)))

data_janina_2 <- data_janina_3 %>%
  # Erwartete Antwort = 1, alle anderen Antworten = 0
  mutate(across(everything(), ~ recode(.x, `0` = 0, `1` = 0, `2` = 1)))

### 5.1.2 Derek ----

data_derek_3 <- data_derek %>%
  mutate(across(c(Int1, Int2, Int3, Int4,  # Erwartung 5
                  Foe1, Foe2, Foe3, Foe4, 
                  Vor1, Vor2, Vor3, Vor4),
                ~ recode(.x, `1` = 0, `2` = 0, `3` = 1, `4` = 1, `5` = 2)),
         across(c(Int5, Int6, Int7, Int8,     # Erwartung 3
                  Foe5, Foe6, Foe7, Foe8,
                  Vor5, Vor6, Vor7, Vor8),
                ~ recode(.x, `1` = 0, `2` = 1, `3` = 2, `4` = 1, `5` = 0)),
         across(c(Int9, Int10, Int11, Int12,    # Erwartung 1
                  Foe9, Foe10, Foe11, Foe12,
                  Vor9, Vor10, Vor11, Vor12),
                ~ recode(.x, `1` = 2, `2` = 1, `3` = 1, `4` = 0, `5` = 0)))

data_derek_2 <- data_derek_3 %>%
  # Erwartete Antwort = 1, alle anderen Antworten = 0
  mutate(across(everything(), ~ recode(.x, `0` = 0, `1` = 0, `2` = 1)))

## 5.2 Scoring Comparison ----

### 5.2.1 Janina ----

### Item parameters 
pair_janina_B <- pair(daten = data_janina_3, m = 3) # 3-point-likert
pair_janina_C <- pair(daten = data_janina_2, m = 2) # binary

summary(pair_janina_B) # Sigma passen
summary(pair_janina_C) # Sigma passen

plot(pair_janina_B) # Schwellen passen
plot(pair_janina_C) # Sigma breit verteilt

### Person parameter
pers_janina_B <- pers(pair_janina_B)
pers_janina_C <- pers(pair_janina_C)

plot(pers_janina_B)
plot(pers_janina_C)

### Reliabilität
summary(pairwise.SepRel(pers_janina_B)) # .55
summary(pairwise.SepRel(pers_janina_C)) # .61

### Itemfit
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_janina_B <- as.data.frame(summary(pairwise.item.fit(pers_janina_B))) 
fit_janina_C <- as.data.frame(summary(pairwise.item.fit(pers_janina_C)))
# Zwei Items (Vor6, Int8) zu hoher Outfit, aber Infit ist OK

### Andersen-Test Median Split
andersentest.pers(pers_janina_B, split = "median") # n.s.
andersentest.pers(pers_janina_C, split = "median") # ***

### Exclusion of Items
pair_janina_C_new <- pair(daten = data_janina_2 %>% 
                        select(-Vor6, -Int8), m = 2) 
pers_janina_C_new <- pers(pair_janina_C)
summary(pairwise.SepRel(pers_janina_C)) 
fit_janina_C_new <- as.data.frame(summary(pairwise.item.fit(pers_janina_C)))
andersentest.pers(pers_janina_C, split = "median")

## Entfernung von Items führt zu mehr Items mit höherem Outfit und keiner
## Verbesserung im Globalen Modelfit. Es werden daher alle Items beibehalten.

### 5.2.2 Derek ----

### Item parameters 
pair_derek_B <- pair(daten = data_derek_3 %>%
                       select(-Vor10), m = 3) # 3-point-likert
pair_derek_C <- pair(daten = data_derek_2, m = 2) # binary

summary(pair_derek_B) # Sigma passen
summary(pair_derek_C) # Sigma passen

plot(pair_derek_B) # Bei Vor10 passt die Schwelle nicht --> Raus
plot(pair_derek_C) # Sigma breit verteilt

### Person parameter
pers_derek_B <- pers(pair_derek_B)
pers_derek_C <- pers(pair_derek_C)

plot(pers_derek_B)
plot(pers_derek_C)

### Reliabilität
summary(pairwise.SepRel(pers_derek_B)) # .36
summary(pairwise.SepRel(pers_derek_C)) # .63

### Itemfit
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_derek_B <- as.data.frame(summary(pairwise.item.fit(pers_derek_B))) 
fit_derek_C <- as.data.frame(summary(pairwise.item.fit(pers_derek_C)))
# Vor6 zu hoher Outfit, aber Infit ist OK

### Andersen-Test Median Split
andersentest.pers(pers_derek_B, split = "median") # n.s.
andersentest.pers(pers_derek_C, split = "median") # n.s.

## 5.3 Diff of item difficulties between cases ----

### 5.3.1 PCM ----

diff_items_PCM_Derek <- as.data.frame(pair_derek_B$threshold) %>% 
  rename("Derek_1"="1", "Derek_2"="2") %>% rownames_to_column()

diff_items_PCM_Janina <- as.data.frame(pair_janina_B$threshold) %>% 
  rename("Janina_1"="1", "Janina_2"="2") %>% rownames_to_column()

diff_items_PCM <- full_join(diff_items_PCM_Derek, diff_items_PCM_Janina) |>
  mutate(Diff_Threshold_1 = round(abs(Derek_1 - Janina_1), 2),
         Diff_Threshold_2 = round(abs(Derek_2 - Janina_2), 2))

### 5.3.2 RM ----

diff_items_RM_Derek <- as.data.frame(pair_derek_C$threshold) %>% 
  rename("Derek"="1") %>% rownames_to_column()

diff_items_RM_Janina <- as.data.frame(pair_janina_C$threshold) %>% 
  rename("Janina"="1") %>% rownames_to_column()

diff_items_RM <- full_join(diff_items_RM_Derek, diff_items_RM_Janina) |>
  mutate(Diff_Threshold = round(abs(Derek - Janina), 2))

# 6. Data Analysis 2: Dimensionality Comparison ----

## 6.1 Janina ----

# Q Matrix für Janina
Q_janina_3D <- tibble(Item = names(data_janina_3),
                      Int = as.integer(str_starts(Item, "Int")),
                      Foe = as.integer(str_starts(Item, "Foe")),
                      Vor = as.integer(str_starts(Item, "Vor"))) |>
  column_to_rownames(var = "Item") |> as.matrix()
storage.mode(Q_janina_3D) <- "numeric"

COV_janina_3D <- matrix(c(FALSE, TRUE,  TRUE, 
                          TRUE,  FALSE, TRUE,
                          TRUE,  TRUE,  FALSE), nrow = 3, byrow = TRUE)

colnames(COV_janina_3D) <- colnames(Q_janina_3D)
rownames(COV_janina_3D) <- colnames(Q_janina_3D)

model_janina_3D_mirt <- mirt.model(Q_janina_3D, COV = COV_janina_3D)
identical(colnames(data_janina_3), rownames(Q_janina_3D))
rowSums(Q_janina_3D)

### 6.1.1 Three-Point-Likert ----
mirt_janina_1D_B <- mirt(data = data_janina_3, model = 1, itemtype = "Rasch",
                         method = "EM", technical = list(NCYCLES = 2000),
                         verbose = TRUE)

mirt_janina_3D_B <- mirt(data = data_janina_3, model = model_janina_3D_mirt,
                         itemtype = "Rasch", method = "QMCEM",
                         quadpts = 3000, TOL = 0.001,
                         technical = list(NCYCLES = 1000),
                         verbose = TRUE)

### 6.1.2 Rasch ----
mirt_janina_1D_C <- mirt(data = data_janina_2, model = 1, itemtype = "Rasch",
                         method = "EM", technical = list(NCYCLES = 2000),
                         verbose = TRUE)

mirt_janina_3D_C <- mirt(data = data_janina_2, model = model_janina_3D_mirt,
                         itemtype = "Rasch", method = "QMCEM",
                         quadpts = 3000, TOL = 0.001,
                         technical = list(NCYCLES = 1000),
                         verbose = TRUE)

### 6.1.3 Model Comparison ----
anova(mirt_janina_1D_B, mirt_janina_3D_B)
anova(mirt_janina_1D_C, mirt_janina_3D_C)

### 6.1.4 Variances and Correlation ----
coef(mirt_janina_1D_B, simplify = TRUE)$cov
coef(mirt_janina_1D_C, simplify = TRUE)$cov

cov2cor(coef(mirt_janina_3D_B, simplify = TRUE)$cov)
cov2cor(coef(mirt_janina_3D_C, simplify = TRUE)$cov)

## 6.2 Derek ----

data_derek_3_new <- data_derek_3 %>% select(-Vor10)
data_derek_2_new <- data_derek_2 %>% select(-Vor10)

# Q Matrix für Derek
Q_derek_3D <- tibble(Item = names(data_derek_3_new),
                      Int = as.integer(str_starts(Item, "Int")),
                      Foe = as.integer(str_starts(Item, "Foe")),
                      Vor = as.integer(str_starts(Item, "Vor"))) |>
  column_to_rownames(var = "Item") |> as.matrix()
storage.mode(Q_derek_3D) <- "numeric"

COV_derek_3D <- matrix(c(FALSE, TRUE,  TRUE, 
                          TRUE,  FALSE, TRUE,
                          TRUE,  TRUE,  FALSE), nrow = 3, byrow = TRUE)

colnames(COV_derek_3D) <- colnames(Q_derek_3D)
rownames(COV_derek_3D) <- colnames(Q_derek_3D)

model_derek_3D_mirt <- mirt.model(Q_derek_3D, COV = COV_derek_3D)
identical(colnames(data_derek_3), rownames(Q_derek_3D))
rowSums(Q_derek_3D)

### 6.1.1 Three-Point-Likert ----
mirt_derek_1D_B <- mirt(data = data_derek_3_new, model = 1, itemtype = "Rasch",
                         method = "EM", technical = list(NCYCLES = 2000),
                         verbose = TRUE)

mirt_derek_3D_B <- mirt(data = data_derek_3_new, model = model_derek_3D_mirt,
                         itemtype = "Rasch", method = "QMCEM",
                        quadpts = 3000, TOL = 0.001,
                        technical = list(NCYCLES = 1000),
                        verbose = TRUE)

### 6.1.2 Rasch ----
mirt_derek_1D_C <- mirt(data = data_derek_2_new, model = 1, itemtype = "Rasch",
                         method = "EM", technical = list(NCYCLES = 2000),
                         verbose = TRUE)

mirt_derek_3D_C <- mirt(data = data_derek_2_new, model = model_derek_3D_mirt,
                         itemtype = "Rasch", method = "QMCEM",
                        quadpts = 3000, TOL = 0.001,
                        technical = list(NCYCLES = 1000),
                        verbose = TRUE)

### 6.1.3 Model Comparison ----
anova(mirt_derek_1D_B, mirt_derek_3D_B)
anova(mirt_derek_1D_C, mirt_derek_3D_C)

### 6.1.4 Variances and Correlation ----
coef(mirt_derek_1D_B, simplify = TRUE)$cov
coef(mirt_derek_1D_C, simplify = TRUE)$cov

cov2cor(coef(mirt_derek_3D_B, simplify = TRUE)$cov)
cov2cor(coef(mirt_derek_3D_C, simplify = TRUE)$cov)

# 7. Data Analysis 3: Measurement Invariance of Cases ----

### 7.1 Data Preparation ----

Case_Gruppen <- bind_rows(
  data_derek_3_new %>% mutate(Case = "Derek"), 
  data_janina_3 %>% mutate(Case = "Janina")) %>% 
  pull(Case) %>% factor(levels = c("Derek", "Janina"))

data_both_3 <- bind_rows(data_derek_3_new, data_janina_3) %>% select(-Vor10)
data_both_2 <- bind_rows(data_derek_2_new, data_janina_2) %>% select(-Vor10)

### 7.2 PCM Modeling and Testing ----

pair_both <- pair(daten = data_both_3, m = 3)
pers_both <- pers(pair_both)
summary(pair_both) 
plot(pair_both) 

## 7.2.1 Model-Fit ----
andersentest.pers(pers_both, split = Case_Gruppen) # ***
andersentest.pers(pers_both, split = "random") # n.s.
andersentest.pers(pers_both, split = "median") # n.s.

# Es gibt einen Gruppen-DIF.

S_both <- summary(pairwise.S(daten = data_both_3, m = 3, split = Case_Gruppen))
# Auffällig: 20 Items

S_both_holm <- S_both %>% as.data.frame() %>%
  rownames_to_column(var = "Item") %>%
  select(Item, `1 p-value`, `2 p-value`) %>%
  pivot_longer(cols = ends_with("p-value"), names_to = "Schwelle", 
               values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

## Nach Holm-Korrektur sind noch 11 Items auffällig.

### 7.2.2 Reliabilität ----
summary(pairwise.SepRel(pers_both)) # .48

### 7.2.3 Itemfit ----
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_both <- as.data.frame(summary(pairwise.item.fit(pers_both))) 
# Infit und Outfit passen

## 7.3 Rasch Modeling and Testing ----

pair_both <- pair(daten = data_both_2, m = 2)
pers_both <- pers(pair_both)
summary(pair_both) 
plot(pair_both) 

### 7.2.1 Model-Fit ----
andersentest.pers(pers_both, split = Case_Gruppen) # ***
andersentest.pers(pers_both, split = "random") # n.s.
andersentest.pers(pers_both, split = "median") # ***

# Es gibt einen Gruppen-DIF.

S_both <- summary(pairwise.S(daten = data_both_2, m = 2, split = Case_Gruppen))
# Auffällig: 20 Items

S_both_holm <- S_both %>% as.data.frame() %>%
  rownames_to_column(var = "Item") %>%
  select(Item, `1 p-value`) %>%
  pivot_longer(cols = ends_with("p-value"), names_to = "Schwelle", 
               values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

## Nach Holm-Korrektur sind noch 12 Items auffällig.

### 7.2.2 Reliabilität ----
summary(pairwise.SepRel(pers_both)) # .59

### 7.2.3 Itemfit ----
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_both <- as.data.frame(summary(pairwise.item.fit(pers_both))) 
# Outfit bei einem Item zu hoch, Infit passt.

# 8. Person-Item-Map -----------------------------------------------------------

## 8.1 Partial Credit Model ----

### 8.1.1 Janina ----

a <- data.frame(pair_janina_B$threshold) %>% 
  rownames_to_column("item_ID") %>%
  pivot_longer(cols = c(X1, X2), names_to = "threshold", values_to = "IP") %>%
  mutate(scale = case_when(str_starts(item_ID, "Int") ~ "interpretation",
                           str_starts(item_ID, "Foe") ~ "planning",
                           str_starts(item_ID, "Vor") ~ "action")) %>%
  mutate(scale = factor(scale, 
                        levels = c("interpretation", "planning", "action"))) %>%
  mutate(item_nr = match(item_ID, unique(item_ID)))
  
b <- data.frame(PP = pers_janina_B$pers$WLE)

plot1 <- ggplot() +
  geom_histogram(data=b, aes(y = PP, x = after_stat(-count)),
                 fill="grey", color="black") +
  scale_x_continuous(expand = c(0, 0), labels = NULL, breaks = NULL) +
  labs(x = NULL, y = "person parameter") +
  ylim(-3, 3) +
  theme_bw()
plot1

plot2 <- ggplot() +
  geom_line(data=a, aes(y = IP, x = item_nr, group=item_nr)) +
  geom_point(data=a, aes(y = IP, x = item_nr, fill = scale), 
             shape = 21, size = 2) +
  scale_x_continuous(expand = c(0.1, 0), labels = NULL, breaks = NULL) +
  scale_y_continuous(position = "right", limits = c(-3, 3)) +
  labs(x = NULL, y = "item parameter") +
  scale_fill_carto_d(palette = "Safe") +
  theme_bw()
plot2

f1 <- plot1+plot2+plot_layout(widths = c(1, 2)) & 
  theme(plot.margin = margin(2, 2, 2, 0), legend.position = "bottom") 
f1

ggsave("figure2.png", f1, width = 17, height=10, units=c("cm"))


### 8.1.2 Derek ----

a <- data.frame(pair_derek_B$threshold) %>% 
  rownames_to_column("item_ID") %>%
  pivot_longer(cols = c(X1, X2), names_to = "threshold", values_to = "IP") %>%
  mutate(scale = case_when(str_starts(item_ID, "Int") ~ "interpretation",
                           str_starts(item_ID, "Foe") ~ "planning",
                           str_starts(item_ID, "Vor") ~ "action")) %>%
  mutate(scale = factor(scale, 
                        levels = c("interpretation", "planning", "action"))) %>%
  mutate(item_nr = match(item_ID, unique(item_ID)))

b <- data.frame(PP = pers_derek_B$pers$WLE)

plot1 <- ggplot() +
  geom_histogram(data=b, aes(y = PP, x = after_stat(-count)),
                 fill="grey", color="black") +
  scale_x_continuous(expand = c(0, 0), labels = NULL, breaks = NULL) +
  labs(x = NULL, y = "person parameter") +
  ylim(-3, 3) +
  theme_bw()
plot1

plot2 <- ggplot() +
  geom_line(data=a, aes(y = IP, x = item_nr, group=item_nr)) +
  geom_point(data=a, aes(y = IP, x = item_nr, fill = scale), 
             shape = 21, size = 2) +
  scale_x_continuous(expand = c(0.1, 0), labels = NULL, breaks = NULL) +
  scale_y_continuous(position = "right", limits = c(-3, 3)) +
  labs(x = NULL, y = "item parameter") +
  scale_fill_carto_d(palette = "Safe") +
  theme_bw()
plot2

f1 <- plot1+plot2+plot_layout(widths = c(1, 2)) & 
  theme(plot.margin = margin(2, 2, 2, 0), legend.position = "bottom") 
f1

ggsave("figure3.png", f1, width = 17, height=10, units=c("cm"))


## 8.2 Rasch Model ----

### 8.2.1 Janina ----

a <- data.frame(pair_janina_C$threshold) %>% 
  rownames_to_column("item_ID") %>%
  rownames_to_column("item_nr") %>%
  mutate(item_nr = as.numeric(item_nr)) %>%
  mutate(scale = case_when(str_starts(item_ID, "Int") ~ "interpretation",
                           str_starts(item_ID, "Foe") ~ "planning",
                           str_starts(item_ID, "Vor") ~ "action")) %>%
  mutate(scale = factor(scale, 
                        levels = c("interpretation", "planning", "action")))

b <- data.frame(PP = pers_janina_C$pers$WLE)

plot1 <- ggplot() +
  geom_histogram(data=b, aes(y = PP, x = after_stat(-count)),
                 fill="grey", color="black") +
  scale_x_continuous(expand = c(0, 0), labels = NULL, breaks = NULL) +
  labs(x = NULL, y = "person parameter") +
  ylim(-3, 3) +
  theme_bw()
plot1

plot2 <- ggplot() +
  geom_point(data=a, aes(y = X1, x = item_nr, fill = scale), 
             shape = 21, size = 2) +
  scale_x_continuous(expand = c(0.1, 0), labels = NULL, breaks = NULL) +
  scale_y_continuous(position = "right", limits = c(-3, 3)) +
  labs(x = NULL, y = "item parameter") +
  scale_fill_carto_d(palette = "Safe") +
  theme_bw()
plot2

f2 <- plot1+plot2+plot_layout(widths = c(1, 2)) & 
  theme(plot.margin = margin(2, 2, 2, 0), legend.position = "bottom") 
f2

ggsave("figure4.png", f2, width = 17, height=10, units=c("cm"))

### 8.2.2 Derek ----

a <- data.frame(pair_derek_C$threshold) %>% 
  rownames_to_column("item_ID") %>%
  rownames_to_column("item_nr") %>%
  mutate(item_nr = as.numeric(item_nr)) %>%
  mutate(scale = case_when(str_starts(item_ID, "Int") ~ "interpretation",
                           str_starts(item_ID, "Foe") ~ "planning",
                           str_starts(item_ID, "Vor") ~ "action")) %>%
  mutate(scale = factor(scale, 
                        levels = c("interpretation", "planning", "action")))

b <- data.frame(PP = pers_derek_C$pers$WLE)

plot1 <- ggplot() +
  geom_histogram(data=b, aes(y = PP, x = after_stat(-count)),
                 fill="grey", color="black") +
  scale_x_continuous(expand = c(0, 0), labels = NULL, breaks = NULL) +
  labs(x = NULL, y = "person parameter") +
  ylim(-3, 3) +
  theme_bw()
plot1

plot2 <- ggplot() +
  geom_point(data=a, aes(y = X1, x = item_nr, fill = scale), 
             shape = 21, size = 2) +
  scale_x_continuous(expand = c(0.1, 0), labels = NULL, breaks = NULL) +
  scale_y_continuous(position = "right", limits = c(-3, 3)) +
  labs(x = NULL, y = "item parameter") +
  scale_fill_carto_d(palette = "Safe") +
  theme_bw()
plot2

f2 <- plot1+plot2+plot_layout(widths = c(1, 2)) & 
  theme(plot.margin = margin(2, 2, 2, 0), legend.position = "bottom") 
f2

ggsave("figure5.png", f2, width = 17, height=10, units=c("cm"))

