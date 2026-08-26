## Code for: Study 2

# 1. Packages ------------------------------------------------------------------
lapply(c("tidyverse", "psych", "pairwise", "patchwork", "TAM", "rcartocolor"), 
       library, character.only=T)

# 2. Data ----------------------------------------------------------------------
data_raw <- read.csv2("Data/Study_2/data_zuerich_likert.csv")
items_matching <- read.csv("Itemzuordnung_Study2.csv")

# 3. Data Check ----------------------------------------------------------------

str(data_raw)
head(data_raw)

# 4. Data Cleaning -------------------------------------------------------------

items_matching_2 <- items_matching %>% na.omit() %>%
  mutate(Skala = case_when(Skala == "Interpretation" ~ "Int",
                           Skala == "Förderung" ~ "Foe",
                           Skala == "Weiteres Vorgehen" ~ "Vor", T ~ NA)) %>%
  select(-Derek...R.Skript, -Janina...R.Skript) %>%
  mutate(Item_ID = paste0(Skala, 1:12),
         Item_ID_Janina = paste0(Skala, 1:12, "_Janina"),
         Item_ID_Derek = paste0(Skala, 1:12, "_Derek"))

## 4.1 Both Cases without matched items ----

data_cleaned <- data_raw %>%
  select(starts_with(c("AV", "LS")), -LS44_03, -LS51_04, -LS51_11) %>%
  rename(any_of(setNames(items_matching_2$Janina...Codebook, 
                         items_matching_2$Item_ID_Janina))) %>%
  rename(any_of(setNames(items_matching_2$Derek..Codebook, 
                         items_matching_2$Item_ID_Derek))) %>%
  mutate(across(everything(), ~ replace(.x, .x %in% c(-9, -1), NA))) %>%
  filter(!if_all(everything(), is.na))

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

# This is only done with Janina, as there are only 18 observations for Derek.

## 5.1 Data Preparation ----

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

## 5.2 Scoring Comparison ----

### 5.2.1 Item parameters ----
pair_janina_B <- pair(daten = data_janina_3, m = 3) # 3-point-likert
pair_janina_C <- pair(daten = data_janina_2, m = 2) # binary

summary(pair_janina_B) # Sigma passen
summary(pair_janina_C) # Sigma passen

plot(pair_janina_B) # Schwellen passen
plot(pair_janina_C) # Sigma breit verteilt

### 5.2.2 Person parameter ----
pers_janina_B <- pers(pair_janina_B)
pers_janina_C <- pers(pair_janina_C)

plot(pers_janina_B)
plot(pers_janina_C)

### 5.2.3 Reliabilität ----
summary(pairwise.SepRel(pers_janina_B)) # .67
summary(pairwise.SepRel(pers_janina_C)) # .69

### 5.2.4 Itemfit ----
### problem_infit  = INFIT < 0.75 | INFIT > 1.33,
### problem_outfit = OUTFIT < 0.75 | OUTFIT > 1.33
fit_janina_B <- as.data.frame(summary(pairwise.item.fit(pers_janina_B))) 
fit_janina_C <- as.data.frame(summary(pairwise.item.fit(pers_janina_C)))
# Vier Items (Vor6, Int8, Foe7, Int6) zu hoher Outfit, aber Infit ist OK

### 5.2.5 Andersen-Test Median Split ----
andersentest.pers(pers_janina_B, split = "median")
andersentest.pers(pers_janina_C, split = "median")

### 5.2.6 Exclusion of Items ----
pair_janina_C <- pair(daten = data_janina_2 %>% 
                        select(-Vor6, -Int8, -Int6), m = 2) 
pers_janina_C <- pers(pair_janina_C)
summary(pairwise.SepRel(pers_janina_C)) 
fit_janina_C <- as.data.frame(summary(pairwise.item.fit(pers_janina_C)))
andersentest.pers(pers_janina_C, split = "median")

## Entfernung von Items führt zu mehr Items mit höherem Outfit und keiner
## Verbesserung im Globalen Modelfit. Es werden daher alle Items beibehalten.
# Die dreistufige Codierung sollte als primäres Scoring verwendet werden. 
# Ihre Schwellen sind geordnet, die mittlere Kategorie liefert zusätzliche 
# inhaltlich relevante Information und die Reliabilität unterscheidet sich nur 
# geringfügig von der binären Codierung. Das binäre Scoring kann ergänzend als 
# Sensitivitätsanalyse berichtet werden.

# 6. Data Analysis 2: Dimensionality Comparison ----

### 6.1 Q Matrices ----

# Eindimensionale Q-Matrix
Q_janina_1D <- matrix(1, nrow = ncol(data_janina_3), ncol = 1)

# Dreidimensionale Q-Matrix
Q_janina_3D <- tibble(Item = names(data_janina_3),
                     Int = as.integer(str_starts(Item, "Int")),
                     Foe = as.integer(str_starts(Item, "Foe")),
                     Vor = as.integer(str_starts(Item, "Vor"))) %>%
  column_to_rownames(var = "Item") %>% as.matrix()

### 6.2 Modeling ----

# Eindimensionales PCM
TAM_janina_1D <- tam.mml(resp=data_janina_3, Q=Q_janina_1D, irtmodel="PCM")

# Dreidimensionales PCM
## Mit Monte Carlo snodes 2000 wegen kleinem Sample
TAM_janina_3D <- tam.mml(resp=data_janina_3, Q=Q_janina_3D, irtmodel="PCM",
                         control = list(snodes = 2000, seed = 1234))

### 6.3 Modellvergleich ----
## 1-Dimensionales Modell scheint besser zu fitten as 3D
IRT.compareModels(TAM_janina_1D, TAM_janina_3D)

# Korrelationen der drei Dimensionen
TAM_janina_3D$variance %>% cov2cor()

## Insgesamt wird 1D bevorzugt und 3D verworfen.

# 7. Data Analysis 3: Measurement Invariance of Cases ----

### 7.1 Data Preparation ----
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

Case_Gruppen <- bind_rows(
  data_derek_3 %>% mutate(Case = "Derek"), 
  data_janina_3 %>% mutate(Case = "Janina")) %>% 
  pull(Case) %>% factor(levels = c("Derek", "Janina"))

data_both <- bind_rows(data_derek_3, data_janina_3)

### 7.2 Modeling and Testing ----

pair_both <- pair(daten = data_both, m = 3)
pers_both <- pers(pair_both)

andersentest.pers(pers_both, split = Case_Gruppen) # n.s.
# keine statistisch signifikanten Hinweise darauf, dass die Itemparameter 
# insgesamt im globalen Test zwischen den Fällen Derek und Janina variieren.

S_both <- summary(pairwise.S(daten = data_both, m = 3, split = Case_Gruppen))
# Auffällig: Int9, Foe5, Foe9, Foe10, Vor1, Vor3, Vor4, Vor10

S_both_holm <- S_both %>% as.data.frame() %>%
  rownames_to_column(var = "Item") %>%
  select(Item, `1 p-value`, `2 p-value`) %>%
  pivot_longer(cols = ends_with("p-value"), names_to = "Schwelle", 
               values_to = "p") %>%
  mutate(p_holm = p.adjust(p, method = "holm"))

## Nach Holm-Korrektur sind noch zwei Items auffällig:
## Int9, Foe9 --> Bei diesen Items ist Formulierung quasi gleich.

## Generell miteinander auswerten, ggf. diese beiden Items dabei entfernen.

# 8. Person-Item-Map -----------------------------------------------------------

## 8.1 Partial Credit Model ----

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

## 8.2 Rasch Model ----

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

ggsave("figure3.png", f2, width = 17, height=10, units=c("cm"))




