library(tidyverse)
library(ordinal)

# OPGAVE 3.1

#Indlæser CSV filen regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv
df_raw <- read.csv2("regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv")

#Åbner datasættet i nyt vindue 
View(df_raw)

#Tjek hvad svarkatagorierne hedder i kolonnen 
unique(df_raw$Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.)


#Rense datasættet
df_clean <- df_raw %>%
  rename(laan_svar = Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.) %>%
  mutate(
    
    #Slå svar for "Dårlig" og "Dårlige" sammen
    laan_svar = ifelse(laan_svar == "Dårlig", "Dårlige", laan_svar)
  ) %>%
  
  #Fjern "Ved ikke" og eventuelle tomme svar (NA)
  filter(!is.na(laan_svar), laan_svar != "Ved ikke") %>%
  
  #Sæt svarene i den rigtige rækkefølge (ordinal faktor)
  mutate(
    laan_svar = factor(
      laan_svar,
      levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
      ordered = TRUE
    )
  )
  
#Tjek fordelingen i tal
table(df_clean$laan_svar)

# Beregn først antal og procent for hver kategori
df_clean_procent <- df_clean %>%
  count(laan_svar) %>%
  mutate(procent = n / sum(n))

# Tegn grafen med procenttal på søjlerne
ggplot(df_clean_procent, aes(x = laan_svar, y = procent)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = scales::percent(procent, accuracy = 0.1)), 
    vjust = -0.5, 
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent, 
    limits = c(0, 0.50) # Giver lidt luft over den højeste søjle til tallet
  ) +
  labs(
    title = "Hvordan ser du mulighederne for at låne penge til din virksomhed?",
    subtitle = "Ekskl. 'Ved ikke'-svar",
    x = "Vurdering af lånemuligheder",
    y = "Andel af virksomheder"
  ) +
  theme_minimal()

# OPGAVE 3.2

# Se resten af kolonnenavnene i datasættet
names(df_clean)[126:ncol(df_clean)]

library(tidyverse)
library(ordinal)

# 1. Klargør datasættet med alle 5 variable (så alle 3 modeller bruger præcis de samme rækker)
df_trinvis <- df_clean %>%
  mutate(
    balance_2021    = as.numeric(gsub(",", ".", as.character(Balance.2021..1.000.kr.))),
    afkastning_2021 = as.numeric(gsub(",", ".", as.character(Afkastningsgrad.2021....))),
    soliditet_2021  = as.numeric(gsub(",", ".", as.character(Soliditetsgrad.2021....))),
    likviditet_2021 = as.numeric(gsub(",", ".", as.character(Likviditetsgrad.2021....))),
    ansatte         = as.numeric(Antal.ansatte.Cvr.nr.)
  ) %>%
  filter(
    !is.na(balance_2021), balance_2021 > 0,
    !is.na(afkastning_2021), !is.na(soliditet_2021),
    !is.na(likviditet_2021), !is.na(ansatte),
    # Frasorter ekstreme outliers i nøgletallene
    soliditet_2021 >= -100 & soliditet_2021 <= 100,
    afkastning_2021 >= -100 & afkastning_2021 <= 100,
    likviditet_2021 >= 0 & likviditet_2021 <= 1000
  ) %>%
  mutate(log_balance = log(balance_2021))

# 2. Kørsel 1: Fuld model med alle 5 forklarende variable
model_1 <- clm(
  laan_svar ~ log_balance + afkastning_2021 + soliditet_2021 + ansatte + likviditet_2021,
  data = df_trinvis,
  threshold = "flexible"
)

# 3. Kørsel 2: Fjern 'ansatte'
model_2 <- clm(
  laan_svar ~ log_balance + afkastning_2021 + soliditet_2021 + likviditet_2021,
  data = df_trinvis,
  threshold = "flexible"
)

# 4. Kørsel 3: Fjern også 'likviditet_2021' (kun de 3 kerneregnskabstal tilbage)
model_3 <- clm(
  laan_svar ~ log_balance + afkastning_2021 + soliditet_2021,
  data = df_trinvis,
  threshold = "flexible"
)

# 5. Udskriv resultaterne og sammenlign modellerne statistisk (Likelihood Ratio Test & AIC)
summary(model_1)
summary(model_2)
summary(model_3)
anova(model_1, model_2, model_3)



# OPGAVE 3.3
# 1. Beregn gennemsnitlig log(Balance) for hver af de 5 svarkategorier
df_figur33 <- df_trinvis %>%
  group_by(laan_svar) %>%
  summarise(
    gnm_log_balance = mean(log_balance, na.rm = TRUE),
    antal = n()
  )

# 2. Tegn søjlediagrammet (inspireret af side 6 i DI-analysen)
ggplot(df_figur33, aes(x = laan_svar, y = gnm_log_balance, fill = laan_svar)) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = round(gnm_log_balance, 2)), 
    vjust = -0.5, 
    size = 4
  ) +
  scale_fill_brewer(palette = "RdYlGn") +
  ylim(0, max(df_figur33$gnm_log_balance) * 1.15) + # Giver luft over søjlerne til tallene
  labs(
    title = "Virksomheder med større balance vurderer lånemulighederne bedre",
    subtitle = "Gennemsnitlig log(Balance) fordelt på vurdering af lånemuligheder (n = 492)",
    x = "Hvordan ser du mulighederne for at låne penge til din virksomhed?",
    y = "Gennemsnitlig log(Balance i 1.000 kr.)"
  ) +
  theme_minimal()








