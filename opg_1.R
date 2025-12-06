#
# Opgave 1.1 – Opstil en model for måling af aktivitet
#
# I skal lave en test i målestok 1:1 som viser en opstilling, hvor sensoren kan bruges til at registrere personaktivitet.

# Trin 1 - Hent filen ned med data som vi indhentede med censoren:
data <- read.csv("DATALOG.TXT")

# Trin 2 - Omdøb kolonnerne:
colnames(data) <- c("tidspunkt", "afstand")

# Trin 3 - Rens dataen:
# Trin 3.1 - Fjern de første irrelevante rækker:
data <- data[-304, ]
data <- data[-c(1:80),]
rownames(data) <- NULL

# Trin 3.2 - Konvertér tidskolonnen til tid som R kan forstå:
data$tidspunkt <- as.POSIXct(data$tidspunkt, format="%Y.%m.%d %H:%M:%S")

# as.POSIXct(...) -> omdanner dato-teksten til et tidspunkts-objekt.

# Trin 4 - Lav en graf over resultaterne:
library(ggplot2)

ggplot(data, aes(x = tidspunkt, y = afstand)) +
  geom_line() +
  labs(title = "Hver 'spike' repræsenterer en forbipasserende",
       x = "Tid",
       y = "Observationsværdi",
       caption = "Kilde: Egen tilvirkning") +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0, margin = margin(t = 20))
  )

# Trin 4 - Lav en algoritme der kan vise os hver gang en person går forbi censoren:
# Trin 4.1 - Vi vælger en tærskelværdi for afstanden:
threshold <- 280
# Når afstanden er under 280, tolker vi det som: “der står en person foran sensoren”
# Når afstanden er over 280, tolker vi det som: “der er fri passage”
# Vi vælger en grænse på 280 cm, da det passer med at det er der døren er. Væggen den måler på når der ikke går nogle forbi, er 315 cm væk.

# Trin 4.2 - Opret en ny kolonne i datasættet, der hedder person.
data$person <- data$afstand < threshold
# For hver måling gælder:
  # TRUE  → afstanden er mindre end 280 → “person til stede”
  # FALSE → afstanden er større eller lig 280 → “ingen person”

# Trin 4.3 - Brug Run Length Encoding til at gruppere TRUE/FALSE-målinger i sammenhængende aktivitetsblokke:
r <- rle(data$person)

# rle() står for Run Length Encoding.
# Finder sammenhængende sekvenser (blokke) af ens værdier i en vektor,
# og gemmer både hvilken værdi blokken har (TRUE/FALSE) og hvor lang blokken er (antal gentagelser).

# rle() laver et objekt med to dele:
# 1. values (Hvilken værdi blokken har (TRUE eller FALSE))
# 2. lengths (Hvor lang blokken er (antal målinger))

# Trin 4.4 - Tæl antal af personer der går forbi:
antal_personer <- sum(r$values == TRUE)

antal_personer
# Den viser der er 12 personer, men det er fordi der er to steder hvor der er  1,5 sekund hvor den registrerer der er nogen,
# så registrere den ikke nogen, og så registrere den noget igen.
# Dette er kun én person, men den tæller det som to.
# Så den tæller 10, og det er også rigtigt der gik nogen forbi, 10 gange.

# Trin 5 - Lav en linje-graf der viser hvor mange besøgende der er pr. minut.
# Trin 5.1 - Hent pakken lubridate til at lave datoer:
library(lubridate)

# Trin 5.2 - Lav en ny variabel med minutter til data-dataframen:
data$minut <- floor_date(data$tidspunkt, unit = "minute")
# floor_date() runder tid ned til den nærmeste hele tidsenhed.
# unit = "minute betyder at den runder ned til nærmeste minut.

# Trin 5.3 - Opret et nyt datasæt med kun minut og person-kolonnerne fra 'data':
df <- data[, c("minut", "person")]

# Trin 5.4 - Find om en person starter i denne række:
df$antal <- df$person & !c(FALSE, head(df$person, -1))
# En person starter i pågældende rækker når:
  # person == TRUE
  # og den forrige række var FALSE

# Trin 5.5 - Tæl hvor mange gange en person starter inden for hvert minut:
pers_antal <- aggregate(antal ~ minut, data = df, FUN = sum)

# aggregate() -> er en funktion, der samler data i grupper og beregner en værdi for hver gruppe. (f.eks. sum, gennemsnit, max, min osv.)
# Vi bruger den til at tælle antal personer pr. minut.

# antal ~ minut -> er en formel, som fortæller R “Grupper data efter minut, og beregn noget for variablen antal inden for hver gruppe.”
# minut = den kolonne, vi grupperer efter
# antal = den kolonne, vi vil lægge sammen
# Så det betyder: “Læg alle værdier i 'antal' sammen for hver unik værdi i minut.”

# Trin 5.6 - Lav plottet:
ggplot(pers_antal, aes(x = minut, y = antal)) +
geom_line() +
  labs(title = "Der går flest forbi kl 12:32",
       x = "Tid (minut)",
       y = "Antal personer",
  caption = "Kilde: Egen tilvirkning")+
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0, margin = margin(t = 20))
  )
