# Pakete laden
library(readxl)
library(dplyr)
library(ggplot2)
library(rmarkdown)


# Farben gemäss BLW
blw_colors <- c(
  blau = "#005293",
  gruen = "#78BE20",
  hellgrau = "#E6E6E6",
  dunkelgrau = "#4D4D4D"
)

#########################################
#####Daten einlesen und bereinigen#######
#########################################

#set working directory
#setwd("") 

# Excel-Datei einlesen
datei <- "Demo_Gesuchsbeurteilungen.xlsx"
daten <- read_excel(datei)
str(daten$ID)
View(daten)

# Spalten 2, 3, 4, 5, 6, 7 und 9 entfernen
daten <- daten[, -c(2, 3, 4, 5, 6, 7, 8, 10)]

# Funktion zur Bereinigung von Text
clean_text <- function(text) {
  text <- as.character(text)
  text[is.na(text)] <- ""
  text <- enc2utf8(text)
  text <- gsub("[[:cntrl:]]", " ", text)
  text <- gsub(" +", " ", text)
  trimws(text)
}

# ID und Name extrahieren
legende <- daten %>%
  select(ID, Name = 2) %>%
  distinct()

# Manuelle Auswahl der Bewertungs- und Textspalten
bewertung_idx <- c(4, 6, 8, 10, 12, 14, 16)
text_idx <- c(3, 5, 7, 9, 11, 13, 15)
entscheid_idx <- c(17)

#Spaltennamen umbenennen
names(daten)[2] = "Name"
names(daten)[3] = "Ausgangslage_Text"
names(daten)[4] = "Ausgangslage_Wert"
names(daten)[5] = "Quantitatives_Wirkungsziel_Text"
names(daten)[6] = "Quantitatives_Wirkungsziel_Wert"
names(daten)[7] = "Lernziel_Text"
names(daten)[8] = "Lernziel_Wert"
names(daten)[9] = "Neuerungen_Text"
names(daten)[10] = "Neuerungen_Wert"
names(daten)[11] = "Wirkungsmonitoring_Text"
names(daten)[12] = "Wirkungsmonitoring_Wert"
names(daten)[13] = "Projektabgrenzung_Text"
names(daten)[14] = "Projektabgrenzung_Wert"
names(daten)[15] = "Traegerschaft_Text"
names(daten)[16] = "Traegerschaft_Wert"
names(daten)[17] = "Entscheid"
names(daten)[18] = "Auflagen_Annahme"
names(daten)[19] = "Gruende_Ablehnung"
names(daten)[20] = "Bemerkungen"

#Durchschnittlicher Wert berechnen Gesamtbeurteilung


berechne_durchschnitt <- function(df, spaltennamen, neue_spalte = "Durchschnitt") {
  # Prüfen, ob alle angegebenen Spalten existieren
  fehlende <- setdiff(spaltennamen, names(df))
  if (length(fehlende) > 0) {
    stop(paste("Folgende Spalten fehlen im DataFrame:", paste(fehlende, collapse = ", ")))
  }
  
  # Durchschnitt berechnen (Zeilenweise)
  df[[neue_spalte]] <- rowMeans(df[, spaltennamen], na.rm = TRUE)
  
  return(df)
}

daten <- berechne_durchschnitt(daten,
                               spaltennamen = c("Ausgangslage_Wert", 
                                                "Quantitatives_Wirkungsziel_Wert", 
                                                "Lernziel_Wert", "Neuerungen_Wert", 
                                                "Wirkungsmonitoring_Wert", 
                                                "Projektabgrenzung_Wert", 
                                                "Traegerschaft_Wert"),
                               neue_spalte = "Mittelwert_Bewertung")

###########################
#####HTML generieren#######
###########################

# Temporäre Rmd-Datei erstellen
temp_rmd <- tempfile(fileext = ".Rmd")

# Inhalt für Rmd-Datei
rmd_content <- c(
  "---",
  "title: \"Beurteilung Projektskizze Demo Gesuchsbeurteilung\"",
  "output: html_document",
  "---",
  "<h2 style='color:#005293; font-size:22px;'>Eingabe: 31. Januar 2050</h2>",
  "",
  "# Ausgangslage",
  "",
  paste0("**", daten$Name, ":** ", daten$Ausgangslage_Text, "\n\n"),
  "",
  "```{r grafik_a, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Ausgangslage_Wert),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Bewertung der Ausgangslage', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "# Wirkungsziele",
  "",
  paste0("**", daten$Name, ":** ", daten$Quantitatives_Wirkungsziel_Text, "\n\n"),
  "",
  "```{r grafik_b, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Quantitatives_Wirkungsziel_Wert),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Bewertung der Wirkungsziele', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "# Lernziele",
  "",
  paste0("**", daten$Name, ":** ", daten$Lernziel_Text, "\n\n"),
  "",
  "```{r grafik_c, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Lernziel_Wert),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Bewertung der Lernziele', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "# Neuerungen",
  "",
  paste0("**", daten$Name, ":** ", daten$Neuerungen_Text, "\n\n"),
  "",
  "```{r grafik_d, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Neuerungen_Wert),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Bewertung der Neuerungen', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "# Wirkungsmonitoring",
  "",
  paste0("**", daten$Name, ":** ", daten$Wirkungsmonitoring_Text, "\n\n"),
  "",
  "```{r grafik_e, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Wirkungsmonitoring_Wert),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Bewertung des Wirkungsmonitorings', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "# Projektabgrenzung",
  "",
  paste0("**", daten$Name, ":** ", daten$Projektabgrenzung_Text, "\n\n"),
  "",
  "```{r grafik_f, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Projektabgrenzung_Wert),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Bewertung der Projektabgrenzung', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "# Tr\u00e4gerschaft",
  "",
  paste0("**", daten$Name, ":** ", daten$Traegerschaft_Text, "\n\n"),
  "",
  "```{r grafik_g, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Traegerschaft_Wert),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Bewertung der Tr\u00e4gerschaft', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "<h2 style='color:#005293; font-size:35px;'>Gesamtpunktzahl</h2>",
  paste0("Durchschnitt aller Bewertungen"),
  "",
  "```{r grafik_h, echo=FALSE, warning=FALSE}",
  "ggplot(data = daten) +",
  "  geom_point(aes(x = Name, y = Mittelwert_Bewertung),",
  "             color = blw_colors['gruen'], size = 4) +",
  "  scale_y_continuous(limits = c(1, 5)) +",
  "  labs(y = 'Gesamtpunktzahl', x = NULL) +",
  "  theme(panel.background = element_rect(fill = blw_colors['hellgrau'], color = NA))",
  "```",
  "---",
  "",
  "---",
  "",
  "<h2 style='color:#005293; font-size:35px;'>Entscheid</h2>",
  paste0("Empfehlen Sie das Projekt zur Annahme?"),
  "",
  paste0("**", daten$Name, ":** ", daten$Entscheid, "\n\n"),
  "---",
  "",
  "<h2 style='color:#005293; font-size:35px;'>Auflagen</h2>",
  paste0("Falls das Projekt zur Annahme empfohlen wurde."),
  "",
  paste0("**", daten$Name, ":** ", daten$Auflagen_Annahme, "\n\n"),
  "---",
  "",
  "<h2 style='color:#005293; font-size:35px;'>Ablehnungsgr\u00fcnde</h2>",
  paste0("Falls das Projekt zur Ablehnung empfohlen wurde."),
  "",
  paste0("**", daten$Name, ":** ", daten$Gruende_Ablehnung, "\n\n"),
  "---",
  "",
  "<h2 style='color:#005293; font-size:35px;'>Weitere Bemerkungen</h2>",
  "",
  paste0("**", daten$Name, ":** ", daten$Bemerkungen, "\n\n")
)

# Schreiben und rendern
# R-Markdown-Datei schreiben
con <- file(temp_rmd, encoding = "UTF-8")
writeLines(rmd_content, con)
close(con)

# Ausgabeordner erstellen
dir.create("berichte", showWarnings = FALSE)

# HTML-Bericht generieren
bericht <- rmarkdown::render(
  temp_rmd,
  output_file = "Gesuchsbeurteilung.html",
  output_dir = normalizePath("berichte")
)

# Bericht im Browser öffnen
browseURL(bericht)
