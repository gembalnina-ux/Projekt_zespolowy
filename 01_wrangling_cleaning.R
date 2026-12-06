# =============================================================================
# Projekt: Analiza cen nieruchomości w największych miastach Polski
# Skrypt:  01_wrangling_cleaning.R
# Zakres:  Data wrangling (standaryzacja danych) oraz data cleansing
#          (kontrola jakości i czyszczenie danych)
# Wynik:   data/processed/data_std.rds
#          data/processed/data_clean.rds
#          output/tables/validation_summary.csv
#          output/tables/log_walidacja.csv
#          output/figures/walidacja_reguly.png
#          output/figures/boxplot_cena_m2_miasta.png
#
# Narzędzia użyte na zajęciach:
#   dplyr, tidyr, stringr (przygotowanie danych),
#   validate (reguły i audyt), errorlocate (lokalizacja i zamiana błędów na NA),
#   dlookr (diagnostyka obserwacji odstających).
#
# Jak uruchamiać: otwórz projekt w RStudio (katalog główny repozytorium)
# i wykonuj skrypt KROK PO KROKU (Ctrl + Enter), czytając komunikaty w konsoli.
# Skrypt uruchamiaj ZAWSZE OD KROKU 0 (albo w całości), bo rejestr zmian
# (log_walidacja) jest tworzony w kroku 0, a ponowne uruchomienie
# pojedynczych kroków dublowałoby wpisy w logu.
#
# ZMIANA: kolejne etapy czyszczenia modyfikują jeden obiekt data_clean
#         (zamiast data_step1 ... data_step5 i dane_do_korekty).
# =============================================================================


# -----------------------------------------------------------------------------
# KROK 0. Pakiety i przygotowanie folderów
# -----------------------------------------------------------------------------
# Jeśli któregoś pakietu brakuje, instalujemy go jednorazowo, np.:
# install.packages(c("tidyverse", "validate", "errorlocate", "dlookr"))

library(tidyverse)   # dplyr, tidyr, stringr, ggplot2
library(validate)    # validator(), confront() - reguły poprawności danych
library(errorlocate) # locate_errors(), replace_errors() - błędy na NA
library(dlookr)      # diagnose_outlier() - diagnostyka obserwacji odstających

# Wspólny styl wykresów projektu (kolory, czcionki, motyw)
source("00_styl_wykresow.R")

# Foldery na wyniki (jeśli już istnieją, nic się nie stanie)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

# Rejestr zmian (log): każda decyzja dotycząca danych zostanie tu zapisana,
# aby proces czyszczenia był przejrzysty i możliwy do odtworzenia.
# Uruchomienie tego kroku zeruje rejestr.
# ZMIANA: kolumna "liczba_rekordow" -> "liczba" + "jednostka", bo nie każdy
#         wpis liczy rekordy (validate liczy naruszenia reguł, errorlocate
#         liczy komórki zamienione na NA).
log_walidacja <- tibble(
  etap      = character(),
  problem   = character(),
  decyzja   = character(),
  liczba    = integer(),
  jednostka = character()
)

# Pomocnicza funkcja dopisująca jeden wiersz do rejestru zmian.
# Operator <<- zapisuje zmianę w obiekcie log_walidacja poza funkcją.
dodaj_do_logu <- function(etap, problem, decyzja, liczba, jednostka = "rekordy") {
  log_walidacja <<- bind_rows(
    log_walidacja,
    tibble(etap = etap, problem = problem, decyzja = decyzja,
           liczba = as.integer(liczba), jednostka = jednostka)
  )
}


# =============================================================================
# CZĘŚĆ A. DATA WRANGLING - przygotowanie i standaryzacja danych
# =============================================================================

# -----------------------------------------------------------------------------
# KROK 1. Import danych surowych
# -----------------------------------------------------------------------------
# Plik oryginalny (data/apartments_pl_2024_01.csv) nie jest nigdy modyfikowany
# ręcznie. file.choose() otwiera okno wyboru pliku: wskaż w nim ten plik.
# Uwaga: przez file.choose() skryptu nie da się uruchomić bez interakcji
# (np. przez Rscript); w razie potrzeby wpisz ścieżkę:
# raw <- read_csv("data/apartments_pl_2024_01.csv")
raw <- read_csv(file.choose())
dim(raw)
glimpse(raw)


# -----------------------------------------------------------------------------
# KROK 2. Ujednolicenie nazw, typów zmiennych i identyfikatora
# -----------------------------------------------------------------------------
# - rename(): nazwy typu "squareMeters" zamieniamy na "square_meters",
#   a kolumnę id na identyfikator obserwacji obs_id,
# - mutate() + across(): ujednolicamy typy zmiennych,
# - str_squish() usuwa zbędne spacje w tekstach.
# Na tym etapie NIE usuwamy rekordów i NIE poprawiamy wartości.

zmienne_tak_nie <- c("has_parking_space", "has_balcony", "has_elevator",
                     "has_security", "has_storage_room")

data_std <- raw %>%
  rename(
    obs_id                = id,
    square_meters         = squareMeters,
    floor_count           = floorCount,
    build_year            = buildYear,
    centre_distance       = centreDistance,
    poi_count             = poiCount,
    school_distance       = schoolDistance,
    clinic_distance       = clinicDistance,
    post_office_distance  = postOfficeDistance,
    kindergarten_distance = kindergartenDistance,
    restaurant_distance   = restaurantDistance,
    college_distance      = collegeDistance,
    pharmacy_distance     = pharmacyDistance,
    building_material     = buildingMaterial,
    has_parking_space     = hasParkingSpace,
    has_balcony           = hasBalcony,
    has_elevator          = hasElevator,
    has_security          = hasSecurity,
    has_storage_room      = hasStorageRoom
  ) %>%
  mutate(
    across(where(is.character), str_squish),
    across(all_of(zmienne_tak_nie), ~ factor(.x, levels = c("no", "yes"))),
    across(c(city, type, ownership, building_material, condition), factor),
    across(c(rooms, floor, floor_count, build_year), as.integer)
  )

# Czy identyfikator jest unikalny? Jeśli nie, skrypt zatrzyma się z błędem.
stopifnot(!anyDuplicated(data_std$obs_id))

glimpse(data_std)
summary(data_std)

# Liczba braków w każdej kolumnie (tylko wstępne rozpoznanie; analizą braków
# zajmuje się osobny etap projektu)
colSums(is.na(data_std))

saveRDS(data_std, "data/processed/data_std.rds")


# =============================================================================
# CZĘŚĆ B. DATA CLEANSING - kontrola jakości i czyszczenie danych
# =============================================================================
# Zasady przyjęte w projekcie:
# - każda zmiana jest uzasadniona i zapisana w rejestrze zmian,
# - wartości niemożliwe zamieniamy na NA, a nie "zgadujemy" poprawnej wartości,
# - obserwacji odstających NIE usuwamy automatycznie, bo mogą być prawdziwe
#   (np. luksusowe apartamenty).

# -----------------------------------------------------------------------------
# KROK 3. Reguły poprawności i audyt danych (pakiet validate)
# -----------------------------------------------------------------------------
# Reguły opisują, jakie dane uznajemy za poprawne. Zakresy ustalono na
# podstawie wiedzy o rynku mieszkaniowym oraz położeniu geograficznym Polski.

reguly <- validator(
  powierzchnia_zakres    = square_meters >= 10 & square_meters <= 500,
  liczba_pokoi           = rooms >= 1,
  cena_dodatnia          = price > 0,
  pietro_nieujemne       = floor >= 0,
  liczba_pieter_budynku  = floor_count >= 1,
  pietro_w_budynku       = floor <= floor_count,
  rok_budowy             = build_year >= 1800 & build_year <= 2024,
  szerokosc_geogr_polska = latitude >= 49 & latitude <= 55,
  dlugosc_geogr_polska   = longitude >= 14 & longitude <= 24.5,
  odleglosc_od_centrum   = centre_distance >= 0
)

# confront() sprawdza dane względem reguł. Argument key wskazuje kolumnę
# z identyfikatorem rekordu. Wynik: TRUE (spełniona), FALSE (naruszona),
# NA (nie da się ocenić, bo brakuje danych).
validation_summary <- confront(data_std, reguly, key = "obs_id") %>%
  summary() %>%
  as_tibble() %>%
  select(name, items, passes, fails, nNA)

print(validation_summary)
write_csv(validation_summary, "output/tables/validation_summary.csv")

# Wykres walidacji w ggplot2 (czytelne opisy reguł, legenda i udziały %).
# Nazwy w opisy_regul muszą zgadzać się z nazwami w validator() powyżej.
opisy_regul <- c(
  powierzchnia_zakres    = "Powierzchnia: 10–500 m²",
  liczba_pokoi           = "Liczba pokoi ≥ 1",
  cena_dodatnia          = "Cena > 0",
  pietro_nieujemne       = "Piętro ≥ 0",
  liczba_pieter_budynku  = "Liczba pięter budynku ≥ 1",
  pietro_w_budynku       = "Piętro ≤ liczba pięter budynku",
  rok_budowy             = "Rok budowy: 1800–2024",
  szerokosc_geogr_polska = "Szerokość geogr.: 49–55°",
  dlugosc_geogr_polska   = "Długość geogr.: 14–24,5°",
  odleglosc_od_centrum   = "Odległość od centrum ≥ 0"
)

# Udział rekordów spełniających / nieocenialnych / naruszających regułę.
# Reguły z największym udziałem braków są na górze wykresu.
wykres_walidacji <- validation_summary %>%
  mutate(opis = factor(opisy_regul[name],
                       levels = opisy_regul[name[order(nNA / items)]])) %>%
  pivot_longer(c(passes, nNA, fails), names_to = "wynik", values_to = "liczba") %>%
  mutate(
    udzial = liczba / items * 100,
    wynik = factor(wynik,
                   levels = c("passes", "nNA", "fails"),
                   labels = c("Reguła spełniona",
                              "Nie do oceny (braki danych)",
                              "Reguła naruszona"))
  ) %>%
  ggplot(aes(x = udzial, y = opis, fill = wynik)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.7) +
  # etykiety tylko na odcinkach szerszych niż 4%, żeby nie zaśmiecać wykresu
  geom_text(aes(label = ifelse(udzial >= 4,
                               paste0(sub(".", ",", round(udzial, 1), fixed = TRUE), "%"),
                               "")),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            size = 4.3) +
  scale_fill_manual(values = c("Reguła spełniona"            = KOLOR_NEUTR,
                               "Nie do oceny (braki danych)" = KOLOR_DRUGI,
                               "Reguła naruszona"            = KOLOR_ALARM),
                    drop = FALSE) +
  scale_x_continuous(limits = c(0, 100.01), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.01))) +
  labs(x = "Udział rekordów", y = NULL, fill = NULL) +
  motyw_raportu_poziomy +
  theme(plot.margin = margin(10, 25, 10, 10))   # miejsce na etykietę "100%"

print(wykres_walidacji)
# ZMIANA: nazwa pliku validate_barplot.png -> walidacja_reguly.png
#         (wykres powstaje w ggplot2, a nie funkcją barplot() z validate).
ggsave("output/figures/walidacja_reguly.png", wykres_walidacji,
       width = 11, height = 6, dpi = 150, bg = "white")

# Jeśli w kolumnie fails są same zera, dane nie zawierają błędów
# w zakresie sprawdzanych reguł.
dodaj_do_logu("Audyt jakości (validate)",
              "Sprawdzenie reguł zakresów i zależności logicznych",
              paste0("Łączna liczba naruszeń reguł: ", sum(validation_summary$fails)),
              sum(validation_summary$fails),
              jednostka = "naruszenia reguł")


# -----------------------------------------------------------------------------
# KROK 4. Duplikaty
# -----------------------------------------------------------------------------
# obs_id jest unikalny, ale to samo ogłoszenie mogło zostać dodane kilka razy
# pod różnymi identyfikatorami. Dlatego porównujemy wszystkie zmienne POZA obs_id.
#
# 4a) Duplikaty całkowite: wszystkie cechy identyczne (łącznie ze współrzędnymi
#     i ceną). Uznajemy je za powtórzone ogłoszenia i usuwamy powtórzenia,
#     pozostawiając pierwsze wystąpienie.
# 4b) Duplikaty częściowe: te same współrzędne, powierzchnia i cena, ale różnice
#     w innych cechach (np. braki w jednym z ogłoszeń). Nie mamy pewności, czy
#     to powtórzenia, więc rekordów NIE usuwamy - tylko je oznaczamy.
data_clean <- data_std %>%
  filter(!duplicated(select(data_std, -obs_id))) %>%            # 4a
  group_by(latitude, longitude, square_meters, price) %>%       # 4b
  mutate(possible_duplicate = n() > 1) %>%
  ungroup()

cat("Duplikaty całkowite (bez obs_id):", nrow(data_std) - nrow(data_clean), "\n")
cat("Rekordy z podejrzeniem duplikatu częściowego:",
    sum(data_clean$possible_duplicate), "\n")

dodaj_do_logu("Duplikaty",
              "Rekordy identyczne we wszystkich zmiennych poza obs_id",
              "Usunięto powtórzenia, pozostawiono pierwsze wystąpienie",
              nrow(data_std) - nrow(data_clean))

dodaj_do_logu("Duplikaty",
              "Te same współrzędne, powierzchnia i cena, lecz różne pozostałe cechy",
              "Nie usunięto - oznaczono zmienną possible_duplicate do dalszej oceny",
              sum(data_clean$possible_duplicate))


# -----------------------------------------------------------------------------
# KROK 5. Spójność kategorii (stringr)
# -----------------------------------------------------------------------------
# Kategorie zmiennej ownership są zapisane po angielsku (condominium,
# cooperative). Funkcja str_detect() pozwala znaleźć wartości zawierające
# znaki inne niż litery a-z (np. polskie litery), czyli niespójne kodowanie.
# Poziomy pozostałych zmiennych kategorycznych (city, type, building_material,
# condition) przejrzano funkcją count() - są zapisane spójnie.

data_clean %>%
  filter(str_detect(as.character(ownership), "[^A-Za-z]")) %>%
  count(ownership)

# Niespójną wartość (w danych: "udział") zamieniamy na NA, bo nie da się
# jej jednoznacznie przypisać do żadnej z pozostałych kategorii.
# Najpierw zapisujemy w logu liczbę takich rekordów, potem je zmieniamy.
dodaj_do_logu("Spójność kategorii",
              "Wartość w zmiennej ownership z niespójnym kodowaniem (np. 'udział')",
              "Zamieniono na NA",
              sum(str_detect(as.character(data_clean$ownership), "[^A-Za-z]"),
                  na.rm = TRUE))

data_clean <- data_clean %>%
  mutate(
    ownership = if_else(str_detect(as.character(ownership), "[^A-Za-z]"),
                        NA_character_, as.character(ownership)),
    ownership = factor(ownership)
  )


# -----------------------------------------------------------------------------
# KROK 6. Lokalizacja błędów i zamiana na NA (pakiet errorlocate)
# -----------------------------------------------------------------------------
# locate_errors() wskazuje, które pola trzeba uznać za błędne, aby rekord
# spełniał wszystkie reguły z kroku 3 (najmniejsza możliwa liczba pól).
# replace_errors() zamienia te pola na NA. Jeśli audyt nie wykazał błędów,
# dane pozostaną bez zmian. Liczymy przyrost NA, czyli liczbę KOMÓREK.

summary(locate_errors(as.data.frame(data_clean), reguly))

braki_przed <- sum(is.na(data_clean))

data_clean <- replace_errors(as.data.frame(data_clean), reguly) %>%
  as_tibble()

cat("Liczba nowych NA po korekcie błędów:", sum(is.na(data_clean)) - braki_przed, "\n")

dodaj_do_logu("Błędy (errorlocate)",
              "Wartości łamiące reguły zakresów i zależności logicznych",
              "Zamieniono na NA (bez zgadywania poprawnych wartości)",
              sum(is.na(data_clean)) - braki_przed,
              jednostka = "komórki zamienione na NA")


# -----------------------------------------------------------------------------
# KROK 7. Zmienne pochodne
# -----------------------------------------------------------------------------
# Tworzymy dwie zmienne pomocnicze (do uzgodnienia w zespole):
# - price_per_m2: cena za metr kwadratowy (porównywalna między mieszkaniami),
# - area_category: kategorie powierzchni utworzone przez case_when().
# relocate() ustawia nowe kolumny obok zmiennych, z których powstały.
# Skrypt 03 nie tworzy tych zmiennych od nowa, tylko przenosi je z data_clean.

data_clean <- data_clean %>%
  mutate(
    price_per_m2 = price / square_meters,
    area_category = case_when(
      square_meters < 40  ~ "do 40 m²",
      square_meters < 60  ~ "40–59 m²",
      square_meters < 80  ~ "60–79 m²",
      square_meters >= 80 ~ "80 m² i więcej"
    ),
    area_category = factor(area_category,
                           levels = c("do 40 m²", "40–59 m²",
                                      "60–79 m²", "80 m² i więcej"))
  ) %>%
  relocate(price_per_m2, .after = price) %>%
  relocate(area_category, .after = square_meters)

count(data_clean, area_category)


# -----------------------------------------------------------------------------
# KROK 8. Obserwacje odstające
# -----------------------------------------------------------------------------
# 8a) Diagnostyka ogólna z pakietu dlookr: liczba i udział obserwacji
#     odstających oraz porównanie średniej z uwzględnieniem i bez nich.
data_clean %>%
  select(price, square_meters, price_per_m2) %>%
  diagnose_outlier()

# 8b) Ceny w miastach bardzo się różnią, dlatego cenę za m2 oceniamy OSOBNO
#     w każdym mieście regułą IQR: wartość jest odstająca, gdy leży poniżej
#     Q1 - 1,5*IQR lub powyżej Q3 + 1,5*IQR. Obserwacje tylko OZNACZAMY.
#     Kolumny q1, q3, iqr są pomocnicze i od razu je usuwamy.
data_clean <- data_clean %>%
  group_by(city) %>%
  mutate(
    q1  = quantile(price_per_m2, 0.25, na.rm = TRUE),
    q3  = quantile(price_per_m2, 0.75, na.rm = TRUE),
    iqr = q3 - q1,
    outlier_price_m2 = price_per_m2 < q1 - 1.5 * iqr |
      price_per_m2 > q3 + 1.5 * iqr
  ) %>%
  ungroup() %>%
  select(-q1, -q3, -iqr)

# Liczba odstających obserwacji w miastach
data_clean %>%
  group_by(city) %>%
  summarize(
    liczba_odstajacych = sum(outlier_price_m2, na.rm = TRUE),
    udzial_proc = round(mean(outlier_price_m2, na.rm = TRUE) * 100, 1)
  ) %>%
  arrange(desc(liczba_odstajacych))

# Wykres pomocniczy: rozkład ceny za m2 w miastach (miasta według mediany)
wykres_outliery <- data_clean %>%
  mutate(miasto = reorder(nazwy_miast[as.character(city)], price_per_m2,
                          median, na.rm = TRUE)) %>%
  ggplot(aes(x = price_per_m2, y = miasto)) +
  geom_boxplot(fill = KOLOR_JASNY, colour = "grey25", width = 0.7,
               outlier.colour = KOLOR_GLOWNY, outlier.alpha = 0.35,
               outlier.size = 1.2) +
  scale_x_continuous(labels = os_liczby) +
  labs(x = "Cena za m² (zł)", y = NULL) +
  motyw_raportu_poziomy

print(wykres_outliery)
ggsave("output/figures/boxplot_cena_m2_miasta.png", wykres_outliery,
       width = 10, height = 7, dpi = 150, bg = "white")

dodaj_do_logu("Obserwacje odstające",
              "Cena za m2 poza zakresem IQR liczonym w obrębie miasta",
              "Nie usunięto - oznaczono zmienną outlier_price_m2 (wartości mogą być rzeczywiste)",
              sum(data_clean$outlier_price_m2, na.rm = TRUE))


# -----------------------------------------------------------------------------
# KROK 9. Zapis zbioru po czyszczeniu i rejestru zmian
# -----------------------------------------------------------------------------
saveRDS(data_clean, "data/processed/data_clean.rds")
write_csv(log_walidacja, "output/tables/log_walidacja.csv")

cat("\nLiczba obserwacji przed czyszczeniem:", nrow(data_std), "\n")
cat("Liczba obserwacji po czyszczeniu:   ", nrow(data_clean), "\n\n")
print(log_walidacja)

# Liczba braków po czyszczeniu (do przekazania do analizy braków)
colSums(is.na(data_clean))


# -----------------------------------------------------------------------------
# KROK 10. Informacje do dalszych etapów
# -----------------------------------------------------------------------------
# Zbiór data_clean.rds jest przekazywany do analizy braków danych.
# Kwestie wymagające dalszej oceny:
# - rekordy z possible_duplicate = TRUE (duplikaty częściowe),
# - rekordy z outlier_price_m2 = TRUE (obserwacje odstające),
# - wartość zmiennej ownership zamieniona na NA.
