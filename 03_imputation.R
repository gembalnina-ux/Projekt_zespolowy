# =============================================================================
# 03_imputation.R
# Imputacja wielokrotna braków danych (MICE) dla zbioru data_clean.rds
# Wejście: data/processed/data_clean.rds
# Wyniki:  data/processed/mice_object.rds   (obiekt mids po poprawce floor)
#          data/processed/data_imputed.rds  (JEDEN zbiór - tylko pomocniczo)
#          output/tables/imputation_summary_na.csv
#          output/tables/floor_kontrola.csv
#          output/tables/imputacja_diag_liczbowe.csv
#          output/tables/imputacja_diag_kategoryczne.csv
#          output/figures/imputacja_trace.png
#          output/figures/imputacja_gestosc_build_year.png
#
# Czas działania pełnych ustawień (m = 5, maxit = 15): ok. 3-5 minut.
# Analizę końcową (model regresji) należy prowadzić na WSZYSTKICH m zbiorach
# z mice_object.rds (with() + pool()); data_imputed.rds (jeden zbiór) służy
# tylko pomocniczo.
# =============================================================================

library(tidyverse)
library(mice)     # po wczytaniu pojawi się komunikat o maskowaniu filter() - nieszkodliwy
library(ggmice)

# Wspólny styl wykresów projektu (kolory, czcionki, motyw)
source("00_styl_wykresow.R")

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

graphics.off()

# -----------------------------------------------------------------------------
# KROK 0. Decyzje metodologiczne (przełączniki)
# -----------------------------------------------------------------------------
# ZMIANA: dwie decyzje wyniesione na górę, aby łatwo zrobić analizę wrażliwości.
#
# condition ma ok. 76% braków. Imputacja takiej ilości wartości oznaczałaby, że
# większość zmiennej powstaje z modelu, a nie z danych. Domyślnie więc brak
# traktujemy jako osobną kategorię "not_given".
#   "not_given" - brak = trzecia kategoria (rekomendowane)
#   "mice"      - imputacja MICE (wariant alternatywny; wymaga zastrzeżenia
#                 w raporcie i analizy wrażliwości)
WARIANT_CONDITION <- "not_given"

# Odległości do punktów usługowych mają górną granicę ok. 5 km (prawdopodobnie
# promień wyszukiwania w źródle), więc NA może oznaczać "nic w promieniu 5 km".
# To ZAŁOŻENIE (nie fakt z danych), do potwierdzenia w dokumentacji źródła.
#   "granica_5km" - NA zastępujemy wartością 5 (rekomendowane)
#   "pmm"         - imputacja PMM (losuje wartości < 5 km, więc zaniża odległości)
WARIANT_ODLEGLOSCI <- "granica_5km"

# centre_distance nie ma tej granicy (sięga 16,5 km) i nie jest tu zmieniane.
odleglosci_5km <- c("school_distance", "clinic_distance", "post_office_distance",
                    "kindergarten_distance", "restaurant_distance",
                    "college_distance", "pharmacy_distance")

# -----------------------------------------------------------------------------
# KROK 1. Wczytanie danych i wybór zmiennych
# -----------------------------------------------------------------------------
data_clean <- readRDS("data/processed/data_clean.rds")

# ZMIANA: price_per_m2 wyłączone z MICE (price i square_meters nie mają braków,
#         więc imputowanie tej zmiennej jest zbędne). Odtwarzamy ją z data_clean.
kolumny_do_wykluczenia <- intersect(
  c("obs_id", "possible_duplicate", "outlier_price_m2",
    "area_category", "price_per_m2"),
  names(data_clean)
)

# ZMIANA: nazwa zmienne_do_imputacji -> dane_do_mice. Obiekt zawiera wszystkie
#         zmienne merytoryczne (także te bez braków, które są tylko predyktorami).
dane_do_mice <- data_clean %>%
  select(-all_of(kolumny_do_wykluczenia)) %>%
  mutate(across(where(is.factor), droplevels))

# Liczba braków przed jakimkolwiek uzupełnianiem (do tabeli podsumowującej)
braki_przed <- sapply(dane_do_mice, function(x) sum(is.na(x)))

# ZMIANA: condition - dodatkowa kategoria zamiast imputacji.
if (WARIANT_CONDITION == "not_given") {
  dane_do_mice <- dane_do_mice %>%
    mutate(condition = fct_na_value_to_level(condition, level = "not_given"))
}

# ZMIANA: odległości - NA = brak obiektu w promieniu 5 km (założenie).
if (WARIANT_ODLEGLOSCI == "granica_5km") {
  dane_do_mice <- dane_do_mice %>%
    mutate(across(all_of(odleglosci_5km), ~ replace_na(.x, 5)))
}

# Co zostanie do imputacji przez MICE?
sapply(dane_do_mice, function(x) sum(is.na(x))) %>%
  .[. > 0]

# -----------------------------------------------------------------------------
# KROK 2. Dobór metod i predyktorów
# -----------------------------------------------------------------------------
set.seed(2026)

init_mice <- mice(dane_do_mice, maxit = 0, printFlag = FALSE)

metody_imp <- init_mice$method
pred_mat   <- init_mice$predictorMatrix

# Metoda zależy od typu zmiennej; zmienne bez braków nie są imputowane ("").
for (kol in names(metody_imp)) {
  if (sum(is.na(dane_do_mice[[kol]])) == 0) {
    metody_imp[kol] <- ""
  } else if (is.numeric(dane_do_mice[[kol]])) {
    metody_imp[kol] <- "pmm"
  } else if (is.factor(dane_do_mice[[kol]])) {
    metody_imp[kol] <- if (nlevels(dane_do_mice[[kol]]) == 2) "logreg" else "polyreg"
  } else {
    metody_imp[kol] <- "cart"
  }
}

# ZMIANA: usunięto post-processing floor z mice(). W wersji autorki NIE egzekwował
#         on warunku floor <= floor_count (po imputacji zostawało 10 naruszeń).
#         Warunek wymuszamy po imputacji, w KROKU 4.

# Predyktory: tylko zmienne merytoryczne, aby model imputacji był stabilny.
# ZMIANA: z listy usunięto price_per_m2 (nie ma go już w danych do MICE).
glowne_pred <- intersect(
  c("city", "square_meters", "rooms", "floor", "floor_count", "build_year",
    "centre_distance", "poi_count", "type", "ownership",
    "building_material", "condition", "price"),
  names(dane_do_mice)
)

pred_mat[, ] <- 0
for (kol in names(dane_do_mice)) {
  if (metody_imp[kol] != "") {
    pred_mat[kol, setdiff(glowne_pred, kol)] <- 1
  }
}

# -----------------------------------------------------------------------------
# KROK 3. Imputacja MICE
# -----------------------------------------------------------------------------
# Funkcja uruchamia mice(); gdyby metoda logreg/polyreg zakończyła się błędem,
# zmienia ostatnią taką zmienną na CART i próbuje ponownie.
# ridge = 1e-2 stabilizuje obliczenia przy współliniowości (patrz loggedEvents).
uruchom_mice_bezpiecznie <- function(df, m = 5, maxit = 15, method,
                                     pred_mat, seed = 2026) {
  akt_metody <- method
  
  for (proba in seq_len(length(akt_metody) + 1)) {
    wynik <- tryCatch(
      mice(df, m = m, maxit = maxit, method = akt_metody,
           predictorMatrix = pred_mat, ridge = 1e-2,
           printFlag = FALSE, seed = seed),
      error = function(e) e
    )
    
    if (inherits(wynik, "mids")) return(wynik)
    
    kandydaci <- names(akt_metody)[akt_metody %in% c("polyreg", "logreg")]
    if (length(kandydaci) == 0) stop(conditionMessage(wynik))
    
    zmienna_do_zmiany <- kandydaci[length(kandydaci)]
    akt_metody[zmienna_do_zmiany] <- "cart"
    message("Zmiana metody imputacji na CART dla zmiennej: ", zmienna_do_zmiany)
  }
  stop("Nie udało się ukończyć imputacji MICE.")
}

set.seed(2026)
imp_surowy <- uruchom_mice_bezpiecznie(
  df = dane_do_mice, m = 5, maxit = 15,
  method = metody_imp, pred_mat = pred_mat, seed = 2026
)

# ZMIANA: ostrzeżenia o współliniowości (loggedEvents) - oglądamy je i opisujemy
#         w raporcie jednym zdaniem. as.mids() w kroku 4 zgubi ten element,
#         więc zapisujemy go od razu.
logged_events <- imp_surowy$loggedEvents
cat("Liczba zdarzeń w loggedEvents:", ifelse(is.null(logged_events), 0, nrow(logged_events)), "\n")
imp_surowy$loggedEvents %>% head()

# -----------------------------------------------------------------------------
# KROK 4. Wymuszenie warunku floor <= floor_count
# -----------------------------------------------------------------------------
# floor i floor_count są imputowane osobno, więc mogą się rozjechać. Po imputacji:
# 1) przechodzimy do postaci "długiej" (wszystkie m zbiorów + dane oryginalne),
# 2) ograniczamy floor do floor_count przez pmin(),
# 3) składamy z powrotem w obiekt mids (as.mids()).
# pmin() zostawia NA, jeśli któraś wartość jest NA, więc nie modyfikuje danych
# oryginalnych (zbiór .imp = 0), gdzie floor i floor_count brakują razem.
liczba_naruszen <- function(obiekt) {
  sapply(seq_len(obiekt$m), function(k) {
    d <- complete(obiekt, k)
    sum(d$floor > d$floor_count, na.rm = TRUE)
  })
}

naruszenia_przed <- liczba_naruszen(imp_surowy)

dlugi <- complete(imp_surowy, action = "long", include = TRUE) %>%
  mutate(floor = pmin(floor, floor_count))

imp_mids <- as.mids(dlugi)

naruszenia_po <- liczba_naruszen(imp_mids)

floor_kontrola <- tibble(
  zbior = seq_len(imp_mids$m),
  naruszenia_przed = naruszenia_przed,
  naruszenia_po    = naruszenia_po
)
print(floor_kontrola)
write_csv(floor_kontrola, "output/tables/floor_kontrola.csv")

# Zabezpieczenie: skrypt zatrzyma się, jeśli warunek nadal jest naruszony.
stopifnot(all(naruszenia_po == 0))

# ZMIANA: kontrola zakresów po imputacji (reguły z 01 nie mogły ocenić rekordów z brakami).
kontrola_zakresow <- tibble()
for (k in seq_len(imp_mids$m)) {
  d <- complete(imp_mids, k)
  kontrola_zakresow <- bind_rows(kontrola_zakresow, tibble(
    zbior = k,
    rok_poza_zakresem   = sum(d$build_year < 1800 | d$build_year > 2024, na.rm = TRUE),
    pietro_ujemne       = sum(d$floor < 0, na.rm = TRUE),
    liczba_pieter_lt_1  = sum(d$floor_count < 1, na.rm = TRUE)
  ))
}
print(kontrola_zakresow)
stopifnot(all(kontrola_zakresow[, -1] == 0))

saveRDS(imp_mids, "data/processed/mice_object.rds")

# -----------------------------------------------------------------------------
# KROK 5. Wykres zbieżności łańcuchów
# -----------------------------------------------------------------------------
# ZMIANA: tylko zmienne liczbowe imputowane (dla kategorycznych nie ma średnich
#         łańcucha). Używamy obiektu imp_surowy, bo as.mids() nie zachowuje
#         statystyk łańcuchów.
# plot_trace() z ggmice zwraca wykres ggplot2, więc nadpisujemy w nim opisy
# paneli (po polsku), kolory 5 zbiorów i motyw, jak na pozostałych wykresach.
etykiety_trace <- c(mean = "średnia", sd = "odchylenie std.",
                    build_year = "rok budowy", floor = "piętro",
                    floor_count = "liczba pięter")
wykres_trace <- plot_trace(imp_surowy,
                           vrb = c("floor_count", "floor", "build_year")) +
  facet_wrap(.ms ~ vrb, dir = "v", ncol = 2, scales = "free_y",
             strip.position = "left",
             labeller = function(l) list(paste(etykiety_trace[as.character(l$.ms)],
                                               etykiety_trace[as.character(l$vrb)],
                                               sep = "\n"))) +
  scale_colour_manual(values = KOLORY_ZBIOROW) +
  scale_y_continuous(labels = os_dziesietne) +
  labs(x = "Iteracja", y = NULL, colour = "Zbiór imputowany") +
  motyw_raportu +
  theme(strip.placement    = "outside",
        strip.text         = element_text(face = "bold", size = 13),
        panel.grid.major.x = element_line(colour = "grey92"))
print(wykres_trace)
ggsave("output/figures/imputacja_trace.png", plot = wykres_trace,
       width = 11, height = 8, dpi = 150, bg = "white")
# Wniosek o stabilizacji łańcuchów wolno wpisać do raportu dopiero po
# obejrzeniu tego wykresu.

# -----------------------------------------------------------------------------
# KROK 6. Diagnostyka: wartości obserwowane a imputowane
# -----------------------------------------------------------------------------
# Braki w tych danych raczej NIE są MCAR, więc różnice między wartościami
# obserwowanymi a imputowanymi są oczekiwane. Pokazujemy je, nie ukrywamy.
kompletne <- list()
for (k in seq_len(imp_mids$m)) {
  kompletne[[k]] <- complete(imp_mids, k)
}

zm_z_brakami <- names(dane_do_mice)[
  sapply(dane_do_mice, function(x) any(is.na(x)))
]

diag_liczbowe    <- tibble()
diag_kategoryczne <- tibble()

for (v in zm_z_brakami) {
  maska <- is.na(dane_do_mice[[v]])
  obs   <- dane_do_mice[[v]][!maska]
  
  if (is.numeric(obs)) {
    # wartości imputowane ze wszystkich m zbiorów
    imput <- unlist(lapply(kompletne, function(d) d[[v]][maska]))
    diag_liczbowe <- bind_rows(diag_liczbowe, tibble(
      zmienna = v, n_imputowanych = sum(maska),
      srednia_obserwowane = round(mean(obs), 2),
      sd_obserwowane      = round(sd(obs), 2),
      srednia_imputowane  = round(mean(imput), 2),
      sd_imputowane       = round(sd(imput), 2)
    ))
  } else {
    obs_ch   <- as.character(obs)
    imput_ch <- unlist(lapply(kompletne, function(d) as.character(d[[v]][maska])))
    kategorie <- sort(unique(c(obs_ch, imput_ch)))
    diag_kategoryczne <- bind_rows(diag_kategoryczne, tibble(
      zmienna   = v,
      kategoria = kategorie,
      udzial_obserwowane_proc = round(sapply(kategorie, function(k) mean(obs_ch == k)) * 100, 1),
      udzial_imputowane_proc  = round(sapply(kategorie, function(k) mean(imput_ch == k)) * 100, 1)
    ))
  }
}

print(diag_liczbowe)
print(diag_kategoryczne, n = 30)
write_csv(diag_liczbowe,     "output/tables/imputacja_diag_liczbowe.csv")
write_csv(diag_kategoryczne, "output/tables/imputacja_diag_kategoryczne.csv")

# Jeden wykres gęstości: obserwowane (granatowy) i imputowane (pomarańczowy).
# ggmice() zwraca wykres ggplot2 - nadpisujemy kolory, opisy i motyw.
wykres_gestosc <- ggmice(imp_mids, aes(x = build_year)) +
  geom_density(linewidth = 1) +
  scale_colour_manual(values = c(observed = KOLOR_GLOWNY, imputed = KOLOR_DRUGI),
                      labels = c(observed = "obserwowane", imputed = "imputowane"),
                      name = NULL) +
  scale_y_continuous(labels = os_dziesietne) +
  labs(x = "Rok budowy", y = "Gęstość") +
  motyw_raportu +
  theme(panel.grid.major.x = element_line(colour = "grey92"))
print(wykres_gestosc)
ggsave("output/figures/imputacja_gestosc_build_year.png", wykres_gestosc,
       width = 10, height = 5.5, dpi = 150, bg = "white")

# -----------------------------------------------------------------------------
# KROK 7. Zapis jednego zbioru uzupełnionego (pomocniczo)
# -----------------------------------------------------------------------------
data_uzupelnione <- complete(imp_mids, action = 1)

# ZMIANA: kontrola zgodności liczby wierszy przed bind_cols().
stopifnot(nrow(data_clean) == nrow(data_uzupelnione))

kolumny_tylko_z_clean <- setdiff(names(data_clean), names(data_uzupelnione))

# Kolumny wyłączone z MICE (obs_id, flagi, price_per_m2, area_category) bierzemy
# z data_clean. ZMIANA: dzięki temu price_per_m2 i area_category mają jedno
# źródło (skrypt 01), z jednolitymi etykietami.
data_imputed <- data_clean %>%
  select(all_of(kolumny_tylko_z_clean)) %>%
  bind_cols(data_uzupelnione) %>%
  select(any_of(names(data_clean)), everything())

# Zabezpieczenie przed przestawieniem kolejności wierszy przez as.mids():
stopifnot(identical(data_imputed$price, data_clean$price))

saveRDS(data_imputed, "data/processed/data_imputed.rds")

# -----------------------------------------------------------------------------
# KROK 8. Podsumowanie braków przed i po
# -----------------------------------------------------------------------------
imputation_summary_na <- tibble(
  zmienna = names(dane_do_mice),
  braki_przed = as.integer(braki_przed[names(dane_do_mice)]),
  braki_po = sapply(data_imputed[names(dane_do_mice)],
                    function(x) sum(is.na(x)))
) %>%
  mutate(
    uzupelniono = braki_przed - braki_po,
    sposob = case_when(
      braki_przed == 0 ~ "bez braków",
      zmienna == "condition" & WARIANT_CONDITION == "not_given" ~ "kategoria not_given",
      zmienna %in% odleglosci_5km & WARIANT_ODLEGLOSCI == "granica_5km" ~ "wartość 5 km (założenie)",
      TRUE ~ "MICE"
    )
  )

print(imputation_summary_na, n = 40)
write_csv(imputation_summary_na, "output/tables/imputation_summary_na.csv")

# -----------------------------------------------------------------------------
# KONIEC SKRYPTU
# -----------------------------------------------------------------------------
cat("\nImputacja zakończona.\n")
cat("Zapisano: data/processed/mice_object.rds (m zbiorów, po poprawce floor)\n")
cat("Zapisano: data/processed/data_imputed.rds (jeden zbiór, pomocniczo)\n")