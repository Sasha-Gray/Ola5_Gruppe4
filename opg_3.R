#
# Opgave 3 – Spørgeskema og Cumulative Link Models
#
#
# Opgave 3.1 – Illustration af spørgsmålet
#
# Hent data fra filen ”regnskaber_industri_transport_byg_5_25000_ansatte_anonym” ind i R
# og lav en grafisk illustration af fordelingen af svarene på spørgsmålet:
# ”Hvordan ser du mulighederne for at låne penge til din virksomhed?”

# Trin 0 - Hent relevante pakker:
library(ggplot2)
library(dplyr)

options(scipen = 999)

# Trin 1 - Indlæs filen;
regnskaber <- read.csv2("regnskaber_industri.csv")

# Trin 2 - Ændre så alle svarmulighederne i første kolonne hedder det samme (lav dårlig om til dårlige):

unique(regnskaber$Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.)   # Se alle værdierne i den første kolonne (vurdering af lånemuligheder)

# Lav værdierne der hedder "Dårlig" om til "Dårlige", så de matcher hele vejen ned:
regnskaber$Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.[
  regnskaber$Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål. == "Dårlig"] <- "Dårlige"

# Trin 3 - Udtræk kolonnen med muligheder for lån, så vi senere kan illustrere hvor mange der svarer hvad:
muligheder <- regnskaber %>% select(Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.)

# Trin 4 - Omdøb kolonnen så den er lettere at arbejde med:
colnames(muligheder) <- c("muligheder.for.laan")

# Trin 5 - Lav svarmulighederne om til en kategori-variabel, så de står i den rigtige ræjkkefølge når vi vil kigge på dem:
muligheder$muligheder.for.laan <- factor(
  muligheder$muligheder.for.laan,
  levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode", "Ved ikke"),
  ordered = FALSE)   # Betyder at der ikke er nogen rangordning / ingen “matematisk” orden

# Trin 6 - Lav grafen der viser fordelingen af svarmulighederne, i antal og procent:
# Trin 6.1 - Lav en dataframe der indeholde antal og procentfordeling af hver svarmulighed:
muligheder_counts <- muligheder %>%
  count(muligheder.for.laan, name = "antal") %>%
  mutate(procent = round(antal / sum(antal) * 100, 1))

# Trin 6.2 - Lav grafen:
ggplot(muligheder_counts, aes(x = muligheder.for.laan, y = antal)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0(procent, "%")), 
            vjust = -0.5, 
            size = 4) +
  labs(
    title = "Flertallet af virksomheder vurderer deres lånemuligheder som gode",
    x = "Virksomhedernes muligheder for at låne penge",
    y = "Antal svar",
    caption = "Kilde: DI's virksomhedspanel") +
  theme_minimal() +
  theme(
    plot.title = element_text(margin = margin(b = 20)),       # afstand under overskriften (b=bottom)
    axis.title.x = element_text(margin = margin(t = 15)),     # afstand over x-aksens titel (t=top)
    axis.text.x = element_text(margin = margin(t = 10)),      # afstand mellem labels og ticks
    plot.caption = element_text(hjust = 0, margin = margin(t = 20))  # afstand over kilden
  )

#
# Opgave 3.2 – Cumulative Link Models
#
# Lav en Cumulative Link Model for spørgsmålet ”Hvordan ser du mulighederne for at låne penge til din virksomhed?”.
# I må selv vurdere, hvilke forklarende variable I ønsker i jeres model. Vær opmærksom på,
# at I kan finde inspiration til forklarende variable i artiklerne ”Historisk nemt at låne penge” og ”Gode muligheder for at låne penge i hele landet”.
#

# Trin 0 - Hent relevante pakker:
library(ggplot2)
library(dplyr)

# Trin 1 - Lav et nyt dataframe der kun indeholder de kolonner/data vi skal bruge (for år 2020):
regnskaber2020 <- regnskaber[ ,c(1, 194, 206, 218)]
# Vi vælger at bruge balancen, soliditetsgraden og afkastningsgraden som forklarende x-variabler.

# Trin 2 - Omdøb kolonnerne:
colnames(regnskaber2020) <- c("muligheder.for.laan", "balance.2020", "afkastningsgrad.2020", "soliditetsgrad.2020")

# Trin 3 - Fjern alle dem der har svaret ved ikke, da de ikke kan bruges her:
regnskaber2020 <- subset(regnskaber2020, muligheder.for.laan != "Ved ikke")

# Trin 4 - Gør y-variablen ordnet (som en ordered factor), så dårlig er nederst og god er øverst. Altså rangér det:
regnskaber2020$muligheder.for.laan <- factor(
  regnskaber2020$muligheder.for.laan,
  levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
  ordered = TRUE)

# Trin 5 - Log balancen (den står i kr.), så den passer til soliditetsgrad og afkastningsgrad som står i procenter, så de kan sammenlignes:
regnskaber2020$log_balance <- log(regnskaber2020$balance.2020)

# Log() gør store tal mindre, og små tal lidt mindre — den komprimerer skalaen.
# Balance-tallet er ofte MEGET større end soliditetsgrad og afkastningsgrad.
# Derfor fylder balance helt vildt meget i modellen, ikke fordi den er vigtigere — bare fordi den har større tal.
# Log() gør skalaerne mere sammenlignelige og reducerer ekstrem skævhed.

# Trin  6 - Lav en clm for hver af de tre kolonner, enkeltvist først.
# Trin 6.1 - Indlæs pakken ordinal, som indeholder clm-modellen:
library(ordinal)

# Estimate = Hvor meget sandsynligheden for at komme i en højere kategori stiger (eller falder), når variablen stiger med 1 enhed.
# p-værdien = Sandsynligheden for at få denne effekt (estimatet), hvis effekten i virkeligheden var 0. P-værdien fortæller, om effekten (estimate) er statistisk signifikant. 
# Altså hvor stor risikoen er for at sammenhængen er tilfældig.

balance_clm <- clm(muligheder.for.laan ~ 
                     log_balance,
                   data = regnskaber2020)

summary(balance_clm)

# Estimat = (0.97840), Jo større balance en virksomhed har desto større er sandsynligheden for, at virksomheden svarer “Gode” eller “Meget gode”.

# P-værdi = (<0.0000000000000002 ***), Effekten er meget signifikant. Der er næsten 0% risiko for, at sammenhængen skyldes tilfældigheder.

afkast_clm <- clm(muligheder.for.laan ~ 
                    afkastningsgrad.2020,
                  data = regnskaber2020)

summary(afkast_clm)

# Estimat = (-0.01277), Højere afkast → dårligere vurdering af lånemuligheder. Når afkastningsgraden stiger, falder sandsynligheden for at virksomheden oplever bedre lånemuligheder.
# Dette estimat er ikke som forventet, da vi ville tro at virksomheder med højere afkast på sine aktiver, ville have bedre muligheder for at låne.
# Dette resultat kan dog muligvis forklares ved at tallene for 2020 kan være stærkt påvirket af ekstraordinære forhold (f.eks. COVID-19).
# Det betyder, at et højt afkast i 2020 ikke nødvendigvis afspejler en stærk og stabil virksomhed, men kan skyldes engangseffekter.
# Samtidig kan virksomheder med lavt eller negativt afkast have haft adgang til hjælpepakker og kredit, som øger deres oplevelse af gode lånemuligheder. 

# P-værdi = (0.00000058 ***), P-værdien er ekstremt lille → afkastningsgraden har en statistisk signifikant effekt. Så modellen finder en sammenhæng.

soliditet_clm <- clm(muligheder.for.laan ~ 
                       soliditetsgrad.2020,
                     data = regnskaber2020)

summary(soliditet_clm)

# Estimat = (0.007630), Når soliditetsgraden stiger med 1 procentpoint, stiger sandsynligheden for at virksomheden vurderer sine lånemuligheder som bedre.
# Soliditeten forbedrer lånemulighederne.

# P-værdi = (0.000000652 ***), Soliditetsgraden har en meget stærk og statistisk signifikant effekt.
# Effekten er ikke tilfældig. Modellen er meget sikker på, at soliditet faktisk betyder noget. Jo højere soliditet → jo større sandsynlighed for at give et positivt svar.

# Trin 7 - Lav en clm for alle tre kolonner:
alle_clm <- clm(muligheder.for.laan ~
                  log_balance +
                  afkastningsgrad.2020 +
                  soliditetsgrad.2020,
                data = regnskaber2020)

summary(alle_clm)

# KONKLUSION:
# Den samlede Cumulative Link Model viser, at virksomhedens størrelse målt ved log(balancen) er den eneste variabel, der har en klar og statistisk signifikant effekt på vurderingen af lånemulighederne (estimate = 0.98, p < 0.001).
# Jo større virksomhedens aktiver er, desto bedre vurderer virksomheden sine lånemuligheder.
# Når der samtidig kontrolleres for balance, har hverken afkastningsgraden eller soliditetsgraden en selvstændig forklarende effekt (p = 0.997 og p = 0.408).
# Dette indikerer, at det primært er virksomhedens størrelse og mulighed for at stille sikkerhed, der driver vurderingen af adgang til kapital.
#
# Hvorfor afviger vores model fra DI’s resultater?
# Vores CLM-model for 2020 viser, at balancen er den klart stærkeste og eneste signifikante forklarende variabel, når alle tre regnskabstal indgår samtidig.
# Soliditetsgraden og afkastningsgraden mister deres signifikans i den samlede model. Dette afviger fra DI’s analyser for 2016 og 2019, hvor både soliditet og afkast også havde selvstændige effekter.
# Forskellen kan forklares ved, at vores data dækker året 2020, som var atypisk pga.
# COVID-19. I 2020 blev soliditet og afkast påvirket af ekstraordinære forhold såsom hjælpepakker og store midlertidige udsving i indtjening, mens balancen ændrede sig langt mindre.
# Når balancen indgår i modellen, optager den derfor langt det meste af variationen, og afkast samt soliditet tilføjer ingen yderligere forklaringskraft.
# Dette ligger stadig i tråd med DI’s overordnede konklusion: at virksomhedens aktiver i alt er den stærkeste indikator for adgang til kredit.

#
# Opgave 3.3 – Illustration af forklarende variable
#
# Lav en grafisk illustration af den ene af jeres forklarende variable og spørgsmålet ”Hvordan ser du mulighederne for at låne penge til din virksomhed?”.
#

# For at kunne lave en graf der viser balancen og svarene til spørgsmålet om lånemuligheder, skal vi først inddele svarene i mindre grupper (Meget dårlige/Dårlig, Neutrale, Gode/Meget gode)

# Trin 0 - Hent relevante pakker:
library(ggplot2)
library(dplyr)
library(tidyr)

# Trin 1 - Lav svargrupper det matcher DI's tabel i deres artikel (Meget dårlige/Dårlig, Neutrale, Gode/Meget gode):
regnskaber2020$svargruppe <- case_when(
  regnskaber2020$muligheder.for.laan %in% c("Meget dårlige", "Dårlige") ~ "Meget dårlige/Dårlige",
  regnskaber2020$muligheder.for.laan == "Neutrale" ~ "Neutrale",
  regnskaber2020$muligheder.for.laan %in% c("Gode", "Meget gode") ~ "Gode/Meget gode")

# Trin 2 - Angiv rækkefølgen på svargupperne, ved at lave dem om til factors:
regnskaber2020$svargruppe <- factor(
  regnskaber2020$svargruppe,
  levels = c("Meget dårlige/Dårlige", "Neutrale", "Gode/Meget gode"),
  ordered = FALSE)

# Trin 2 - Beregn den gennemsnitlige log_balance og indsæt i et dataframe:
plotdata <- regnskaber2020 %>%
  group_by(svargruppe) %>%
  summarise(gennemsnit_log_balance = mean(log_balance, na.rm = TRUE) )

# Trin 3 - Lav en graf med balancen og svarene på spørgsmålet:
ggplot(plotdata, aes(x = svargruppe, y = gennemsnit_log_balance, fill = svargruppe)) +
  geom_col() +
  scale_fill_manual(values = c("lightgrey", "black", "steelblue")) +
  labs(
    title = "Virksomheder med større balance vurderer lånemulighederne bedre",
    x = "",
    y = "Gennemsnitlig log(balance)",
    caption = "Kilde: DI's virksomhedspanel og Bisnode") +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(margin = margin(b = 20)),       # afstand under overskriften (b=bottom)
    axis.text.x = element_text(margin = margin(t = 10)),      # afstand mellem labels og ticks
    plot.caption = element_text(hjust = 0, margin = margin(t = 20))  # afstand over kilden
  )

# Trin 4 - Lav en graf med både soliditetsgrad og afkastningsgrad sat sammen med svarene på spørgsmålet:
# Trin 4.1 - Beregn den gennemsnitlige soliditets- og afkastningsgrad og indsæt i et dataframe:
plotdata2 <- regnskaber2020 %>%
  group_by(svargruppe) %>%
  summarise(
    gennemsnit_soliditet = mean(soliditetsgrad.2020, na.rm = TRUE),
    gennemsnit_afkast    = mean(afkastningsgrad.2020, na.rm = TRUE) )

# Trin 4.2 - Gør dataframen lang i stedet for bred. Sæt solidtets- og afkastningsgrad i samme kolonne under hinanden. Dette er så vi kan bruge facet_wrap i plottet, så graferne står ved siden af hinanden:
plotdata2 <- plotdata2 %>%
  pivot_longer(
    cols = c(gennemsnit_soliditet, gennemsnit_afkast),
    names_to = "variabel",
    values_to = "gennemsnit")
  
# Trin 4.3 - Lav to grafer ved siden af hinanden med facet_wrap:
ggplot(plotdata2, aes(x = svargruppe, y = gennemsnit, fill = svargruppe)) +
    geom_col() +
    scale_fill_manual(values = c("lightgrey", "black", "steelblue")) +
    facet_wrap(~ variabel, nrow = 1) +
    labs(
      title = "Soliditetsgrad hænger tydeligt sammen med vurderingen af lånemuligheder",
      subtitle = " – afkastningsgrad gør ikke",
      x = "",
      y = "Gennemsnit i %",
      caption = "Kilde: DI's virksomhedspanel og Bisnode") +
    theme_minimal() +
    theme(
      legend.position = "none",
      axis.text.x = element_text(margin = margin(t = 10)),
      plot.caption = element_text(hjust = 0, margin = margin(t = 20))
    )

# KONKLUSION:
# Hvor DI’s figurer viser en tydelig trappeeffekt for afkastningsgraden, ser vi ikke samme mønster i vores data for 2020.
# Det skyldes, at afkastningsgraden i 2020 blev stærkt påvirket af COVID-19, nedlukninger og ekstraordinære forhold, som skabte store udsving i virksomhedernes indtjening.
# Dermed er afkastningsgraden langt mere volatil og mister sin forklaringskraft i forhold til vurderingen af lånemuligheder.
# Dette understøttes også af vores CLM-model, hvor afkastningsgraden ikke er signifikant, når der kontrolleres for soliditet og balance.





