# =============================================================================
# Projekt: Analiza cen nieruchomości w największych miastach Polski
# Skrypt:  00_styl_wykresow.R
# Zakres:  Wspólny styl wszystkich wykresów projektu (kolory, czcionki, motyw).
#          Skrypty 01, 02 i 03 wczytują ten plik poleceniem:
#          source("00_styl_wykresow.R")
#          Zmiana w tym pliku zmienia wygląd wykresów we wszystkich skryptach.
# =============================================================================

# Paleta kolorów projektu
KOLOR_GLOWNY  <- "#2F5D8C"   # granatowy: wyróżniona kategoria (np. MICE, obserwowane)
KOLOR_DRUGI   <- "#E0A458"   # pomarańczowy: druga kategoria (np. hot-deck, imputowane)
KOLOR_NEUTR   <- "#BDBDBD"   # szary: punkt odniesienia (np. średnia, reguła spełniona)
KOLOR_ALARM   <- "#B23A48"   # czerwony: błędy / naruszenia
KOLOR_JASNY   <- "#C6D4E1"   # jasnoniebieski: wypełnienie (np. pudełka boxplotu)
KOLORY_ZBIOROW <- c("#2F5D8C", "#E0A458", "#6A9A6E", "#B23A48", "#8C8C8C")  # 5 zbiorów MICE

# Motyw wszystkich wykresów: duża czcionka (czytelna w raporcie),
# legenda na dole, bez tytułu na wykresie (podpis jest w raporcie).
motyw_raportu <- theme_minimal(base_size = 15) +
  theme(legend.position    = "bottom",
        legend.text        = element_text(size = 14),
        strip.text         = element_text(face = "bold", size = 15),
        axis.text          = element_text(size = 13, colour = "grey20"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor   = element_blank(),
        panel.spacing      = unit(1.5, "lines"),
        plot.background    = element_rect(fill = "white", colour = NA))

# Wariant dla wykresów poziomych (kategorie na osi Y): pionowe linie siatki
motyw_raportu_poziomy <- motyw_raportu +
  theme(panel.grid.major.x = element_line(colour = "grey90"),
        panel.grid.major.y = element_blank())

# Liczba z przecinkiem dziesiętnym: 1 miejsce po przecinku dla wartości >= 10,
# 2 miejsca dla mniejszych (np. 26,9 i 2,47)
liczba_z_przecinkiem <- function(x) {
  sub(".", ",", ifelse(x >= 10, sprintf("%.1f", x), sprintf("%.2f", x)), fixed = TRUE)
}

# Etykiety osi: przecinek dziesiętny i spacja jako separator tysięcy
os_liczby <- function(x) format(x, big.mark = " ", decimal.mark = ",",
                                scientific = FALSE, trim = TRUE)

# Etykiety osi: tylko przecinek dziesiętny, bez separatora tysięcy (np. lata)
os_dziesietne <- function(x) format(x, decimal.mark = ",",
                                    scientific = FALSE, trim = TRUE)

# Nazwy miast z polskimi znakami (w danych zapisane bez nich)
nazwy_miast <- c(bialystok = "Białystok", bydgoszcz = "Bydgoszcz",
                 czestochowa = "Częstochowa", gdansk = "Gdańsk", gdynia = "Gdynia",
                 katowice = "Katowice", krakow = "Kraków", lodz = "Łódź",
                 lublin = "Lublin", poznan = "Poznań", radom = "Radom",
                 rzeszow = "Rzeszów", szczecin = "Szczecin", warszawa = "Warszawa",
                 wroclaw = "Wrocław")
