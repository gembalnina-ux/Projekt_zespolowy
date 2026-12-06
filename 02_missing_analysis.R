# =============================================================================
# Projekt: Analiza cen nieruchomości w największych miastach Polski
# Skrypt:  02_missing_analysis.R
# Zakres:  Analiza braków danych oraz eksperymentalne porównanie metod imputacji
# Wejście: data/processed/data_clean.rds   (wynik skryptu 01)
# Wyniki:  output/tables/missing_summary.csv
#          output/tables/missing_cases_top.csv
#          output/tables/missing_vs_observed.csv
#          output/tables/missing_by_city.csv
#          output/tables/simulation_results.csv
#          oraz wykresy w output/figures/
#
# Narzędzia z zajęć: dplyr, tidyr, ggplot2, naniar, VIM, mice, ggmice.
# Skrypt wykonuj KROK PO KROKU (Ctrl + Enter). Symulacja (krok 5) trwa
# kilka minut - to normalne.
# =============================================================================


# -----------------------------------------------------------------------------
# KROK 0. Pakiety i dane
# -----------------------------------------------------------------------------
# install.packages(c("tidyverse", "naniar", "VIM", "mice", "ggmice"))

library(tidyverse)
library(naniar)   # miss_var_summary()
library(VIM)      # aggr(), hotdeck()
library(mice)     # mice(), md.pattern()
# ZMIANA: po wczytaniu mice pojawia się komunikat, że mice maskuje filter()
#         z pakietu stats. To nieszkodliwe: w skrypcie używamy dplyr::filter().
library(ggmice)   # plot_pattern()

# Wspólny styl wykresów projektu (kolory, czcionki, motyw)
source("00_styl_wykresow.R")

dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

data_clean <- readRDS("data/processed/data_clean.rds")

# Do analizy braków bierzemy tylko zmienne merytoryczne.
# Identyfikator, flagi z czyszczenia i zmienne pochodne pomijamy.
dane <- data_clean %>%
  select(-obs_id, -possible_duplicate, -outlier_price_m2,
         -price_per_m2, -area_category)

dim(dane)


# =============================================================================
# CZĘŚĆ A. ROZPOZNANIE BRAKÓW
# =============================================================================

# -----------------------------------------------------------------------------
# KROK 1. Liczba i udział braków w każdej zmiennej
# -----------------------------------------------------------------------------
missing_summary <- miss_var_summary(dane) %>%
  mutate(pct_miss = round(pct_miss, 2)) %>%
  rename(zmienna = variable, liczba_brakow = n_miss, udzial_brakow_proc = pct_miss)

print(missing_summary, n = 30)
write_csv(missing_summary, "output/tables/missing_summary.csv")

# Wykres: udział braków w zmiennych (tylko zmienne z brakami, od największego)
wykres_braki <- missing_summary %>%
  filter(liczba_brakow > 0) %>%
  ggplot(aes(x = udzial_brakow_proc, y = reorder(zmienna, udzial_brakow_proc))) +
  geom_col(fill = KOLOR_GLOWNY, width = 0.7) +
  # poniżej 1% dwa miejsca po przecinku (np. 0,01% zamiast 0%)
  geom_text(aes(label = paste0(sub(".", ",", ifelse(udzial_brakow_proc < 1,
                                                    sprintf("%.2f", udzial_brakow_proc),
                                                    sprintf("%.1f", udzial_brakow_proc)),
                                   fixed = TRUE), "%")),
            hjust = -0.15, size = 4.3) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Udział braków", y = NULL) +
  motyw_raportu_poziomy +
  theme(plot.margin = margin(10, 25, 10, 10))
print(wykres_braki)
ggsave("output/figures/braki_udzial_zmienne.png", wykres_braki,
       width = 10, height = 7, dpi = 150, bg = "white")


# -----------------------------------------------------------------------------
# KROK 2. Obserwacje z największą liczbą braków
# -----------------------------------------------------------------------------
# Ile braków ma pojedynczy rekord? Rozkład liczby braków na obserwację:
rozklad_brakow_na_rekord <- dane %>%
  mutate(n_brakow = rowSums(is.na(.))) %>%
  count(n_brakow) %>%
  mutate(udzial_proc = round(n / sum(n) * 100, 1))

print(rozklad_brakow_na_rekord)

# Dziesięć rekordów z największą liczbą braków (z identyfikatorem obs_id)
missing_cases_top <- data_clean %>%
  mutate(n_brakow = rowSums(is.na(dane))) %>%
  arrange(desc(n_brakow)) %>%
  select(obs_id, city, n_brakow) %>%
  head(10)

print(missing_cases_top)
write_csv(missing_cases_top, "output/tables/missing_cases_top.csv")


# -----------------------------------------------------------------------------
# KROK 3. Czytelne wzorce współwystępowania braków
# -----------------------------------------------------------------------------
dane_tylko_braki <- dane %>%
  select(where(~ any(is.na(.))))

# Zostawiamy 15 najczęstszych wzorców braków, żeby siatka była czytelna
top_wzorce <- dane_tylko_braki %>%
  mutate(.wzorzec = apply(is.na(.), 1, paste, collapse = "")) %>%
  add_count(.wzorzec) %>%
  filter(.wzorzec %in% (distinct(., .wzorzec, n) %>% slice_max(n, n = 15) %>% pull(.wzorzec))) %>%
  select(-.wzorzec, -n)

# plot_pattern() z ggmice zwraca wykres ggplot2, więc nadpisujemy w nim kolory,
# opisy osi (po polsku) i czcionki, aby pasował do pozostałych wykresów.
# Górna oś: nazwy zmiennych; prawa oś: liczba braków we wzorcu.
wykres_wzorce <- plot_pattern(
  top_wzorce,
  square = TRUE,
  rotate = TRUE
) +
  scale_fill_manual(values = c(observed = KOLOR_NEUTR, missing = KOLOR_DRUGI),
                    labels = c(observed = "wartość obecna", missing = "brak")) +
  labs(x = "Liczba braków w kolumnie (w pokazanych wzorcach)",
       y = "Liczba rekordów z danym wzorcem", caption = NULL) +
  theme(text               = element_text(size = 14),
        axis.text          = element_text(size = 12, colour = "grey20"),
        axis.title.x.top   = element_blank(),
        axis.title.y.right = element_blank(),
        legend.position    = "bottom",
        legend.text        = element_text(size = 14),
        plot.background    = element_rect(fill = "white", colour = NA))

ggsave("output/figures/braki_wzorce.png", wykres_wzorce,
       width = 11, height = 8, dpi = 150, bg = "white")

# Wykres pomocniczy z pakietu VIM (grafika bazowa R, nie ggplot2) -
# te same kolory co na pozostałych wykresach, większa czcionka.
png("output/figures/braki_vim_aggr.png", width = 1650, height = 1000, res = 150)
par(mar = c(9, 5, 2, 2))
aggr(
  dane_tylko_braki,
  numbers = FALSE,
  sortVars = TRUE,
  cex.axis = 1,
  cex.lab = 1.2,
  las = 2,
  col = c(KOLOR_NEUTR, KOLOR_DRUGI),
  ylab = c("Udział braków", "Wzorce braków")
)
dev.off()


# -----------------------------------------------------------------------------
# KROK 4. Czy braki zależą od zmiennych obserwowanych? (wskazówki o mechanizmie)
# -----------------------------------------------------------------------------
# Mechanizmu braków (MCAR, MAR, MNAR) nie da się udowodnić statystycznie,
# ale można sprawdzić, czy występowanie braków zależy od zmiennych kompletnych.
# Jeśli tak, brak danych NIE jest MCAR (jest co najmniej MAR).
# Dla każdej zmiennej z brakami budujemy regresję logistyczną:
#   wskaźnik braku (1 = brak, 0 = jest wartość) ~ zmienne kompletne.

# ZMIANA: nazwa predyktory -> zmienne_kompletne (to zmienne bez braków
#         używane w teście; predyktory eksperymentu są zdefiniowane w kroku 5a).
zmienne_kompletne <- c("city", "square_meters", "rooms", "price",
                       "centre_distance", "poi_count")

zmienne_z_brakami <- c("type", "floor", "floor_count", "build_year",
                       "building_material", "condition", "has_elevator",
                       "college_distance")

sprawdz_mechanizm <- function(zmienna) {
  baza <- dane %>%
    select(all_of(zmienne_kompletne)) %>%
    mutate(brak = as.integer(is.na(dane[[zmienna]])))
  
  model0 <- glm(brak ~ 1, data = baza, family = binomial)
  model1 <- suppressWarnings(glm(brak ~ ., data = baza, family = binomial))
  
  tibble(
    zmienna      = zmienna,
    udzial_brakow_proc = round(mean(baza$brak) * 100, 1),
    p_wartosc_testu_LR = anova(model0, model1, test = "Chisq")$`Pr(>Chi)`[2],
    pseudo_R2_McFadden = round(1 - model1$deviance / model1$null.deviance, 3)
  )
}

# ZMIANA: pętla for + bind_rows() zamiast purrr::map_dfr() (zgodność z zajęciami).
# Pętla dla każdej zmiennej z brakami wywołuje sprawdz_mechanizm() i zbiera
# jednowierszowe wyniki do listy, którą potem łączymy w jedną tabelę.
lista_mechanizm <- list()
for (z in zmienne_z_brakami) {
  lista_mechanizm[[z]] <- sprawdz_mechanizm(z)
}

missing_vs_observed <- bind_rows(lista_mechanizm) %>%
  mutate(p_wartosc_testu_LR = signif(p_wartosc_testu_LR, 3))

print(missing_vs_observed)
write_csv(missing_vs_observed, "output/tables/missing_vs_observed.csv")

# Udział braków w podziale na miasta (czy braki skupiają się w niektórych miastach?)
missing_by_city <- data_clean %>%
  group_by(city) %>%
  summarize(across(all_of(c("type", "floor", "build_year",
                            "building_material", "condition", "has_elevator")),
                   ~ round(mean(is.na(.x)) * 100, 1)),
            liczba_ogloszen = n())

print(missing_by_city, n = 20)
write_csv(missing_by_city, "output/tables/missing_by_city.csv")

wykres_miasta <- missing_by_city %>%
  pivot_longer(-c(city, liczba_ogloszen), names_to = "zmienna",
               values_to = "udzial_brakow") %>%
  mutate(miasto = factor(nazwy_miast[as.character(city)],
                         levels = rev(unname(nazwy_miast)))) %>%
  ggplot(aes(x = zmienna, y = miasto, fill = udzial_brakow)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = sub(".", ",", udzial_brakow, fixed = TRUE),
                colour = udzial_brakow > 60),
            size = 4, show.legend = FALSE) +
  scale_fill_gradient(low = "white", high = KOLOR_GLOWNY, limits = c(0, 100),
                      labels = function(x) paste0(x, "%")) +
  scale_colour_manual(values = c(`FALSE` = "grey15", `TRUE` = "white")) +
  labs(x = NULL, y = NULL, fill = "Udział braków") +
  motyw_raportu +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 30, hjust = 1),
        legend.key.width = unit(2, "cm"))

print(wykres_miasta)
ggsave("output/figures/braki_miasta_zmienne.png", wykres_miasta,
       width = 10, height = 8, dpi = 150, bg = "white")


# =============================================================================
# CZĘŚĆ B. EKSPERYMENT: porównanie metod imputacji
# =============================================================================
# Idea: bierzemy rekordy, w których zmienna jest ZNANA, celowo ukrywamy część
# wartości (10% lub 30%), uzupełniamy je różnymi metodami i sprawdzamy, jak
# dobrze metody odtworzyły prawdziwe wartości. Oryginały są zachowane, więc
# możemy to ocenić.
#
# Zmienne liczbowe:     metody: średnia (punkt odniesienia), PMM (mice),
#                       hot-deck (VIM, dawcy z tego samego miasta); miara: RMSE
# Zmienne kategoryczne: metody: dominanta, hot-deck, mice (logreg/polyreg);
#                       miary: trafność oraz zniekształcenie rozkładu kategorii
#
# ZMIANA: MICE w eksperymencie używa tych samych 13 predyktorów i tych samych
#         metod co imputacja końcowa w skrypcie 03 (condition z kategorią
#         "not_given", ridge = 0.01). Dzięki temu eksperyment ocenia dokładnie
#         tę metodę, która jest potem stosowana. Wcześniej było 6 predyktorów.
#         Niekompletne predyktory (np. floor_count, type) są w próbie
#         uzupełniane razem z badaną zmienną, tak jak w skrypcie 03.
# Ograniczenie: wartości ukrywamy całkowicie losowo (MCAR), a rzeczywiste
# braki MCAR nie są (krok 4), więc wyniki mają charakter orientacyjny.

# -----------------------------------------------------------------------------
# KROK 5a. Funkcje pomocnicze
# -----------------------------------------------------------------------------
set.seed(2026)

N_PROBA     <- 3000   # ile rekordów losujemy do jednego eksperymentu
N_POWTORZEN <- 3      # ile razy powtarzamy ukrywanie wartości (stabilność wyniku)
PROCENTY    <- c(0.10, 0.30)

# Predyktory jak w imputacji końcowej (glowne_pred w skrypcie 03)
predyktory_imp <- c("city", "square_meters", "rooms", "floor", "floor_count",
                    "build_year", "centre_distance", "poi_count", "type",
                    "ownership", "building_material", "condition", "price")

# Funkcja przygotowuje próbę: rekordy ze znaną wartością zmiennej + predyktory.
# condition: brak = kategoria "not_given" (jak w skrypcie 03).
przygotuj_probe <- function(zmienna) {
  dane %>%
    mutate(condition = fct_na_value_to_level(condition, level = "not_given")) %>%
    select(all_of(union(zmienna, predyktory_imp))) %>%
    drop_na(all_of(zmienna)) %>%
    slice_sample(n = N_PROBA) %>%
    mutate(across(where(is.factor), droplevels)) %>%
    as.data.frame()
}

# Funkcja uzupełnia ukryte wartości wybraną metodą i zwraca wektor
# wartości imputowanych dla pozycji idx.
imputuj <- function(test, zmienna, idx, metoda, seed) {
  typ_kategoryczny <- is.factor(test[[zmienna]])
  
  if (metoda == "srednia_lub_dominanta") {
    if (typ_kategoryczny) {
      dominanta <- names(sort(table(test[[zmienna]]), decreasing = TRUE))[1]
      return(factor(rep(dominanta, length(idx)), levels = levels(test[[zmienna]])))
    } else {
      return(rep(mean(test[[zmienna]], na.rm = TRUE), length(idx)))
    }
  }
  
  if (metoda == "hotdeck") {
    test$.id <- seq_len(nrow(test))
    wynik <- hotdeck(test, variable = zmienna, domain_var = "city",
                     imp_var = FALSE)
    return(wynik[[zmienna]][match(idx, wynik$.id)])
  }
  
  if (metoda == "mice") {
    # Metoda dla każdej zmiennej z brakami - ta sama reguła co w skrypcie 03.
    # Predyktorami są wszystkie pozostałe kolumny próby (13 predyktorów).
    metody <- sapply(test, function(x) {
      if (!anyNA(x)) ""
      else if (is.numeric(x)) "pmm"
      else if (nlevels(x) == 2) "logreg"
      else "polyreg"
    })
    imp <- mice(test, m = 1, maxit = 5, method = metody, ridge = 1e-2,
                printFlag = FALSE, seed = seed)
    return(complete(imp)[[zmienna]][idx])
  }
}

# Jeden eksperyment: ukrycie wartości -> imputacja trzema metodami -> miary
# ZMIANA: pętla for + bind_rows() zamiast purrr::map_dfr().
# Pętla przechodzi po trzech metodach imputacji i dla każdej liczy miary jakości.
jeden_eksperyment <- function(zmienna, proc, powtorzenie) {
  baza <- przygotuj_probe(zmienna)
  n <- nrow(baza)
  idx <- sample(seq_len(n), size = round(proc * n))
  prawda <- baza[[zmienna]][idx]
  
  test <- baza
  test[[zmienna]][idx] <- NA
  
  metody <- c("srednia_lub_dominanta", "hotdeck", "mice")
  kategoryczna <- is.factor(baza[[zmienna]])
  lista_metod <- list()
  
  for (m in metody) {
    uzupelnione <- imputuj(test, zmienna, idx, m, seed = 1000 + powtorzenie)
    pelna <- baza
    pelna[[zmienna]][idx] <- uzupelnione
    
    if (!kategoryczna) {
      lista_metod[[m]] <- tibble(
        zmienna = zmienna, procent_ukrytych = proc * 100,
        powtorzenie = powtorzenie, metoda = m,
        RMSE = sqrt(mean((as.numeric(uzupelnione) - prawda)^2)),
        obciazenie = mean(as.numeric(uzupelnione) - prawda),
        trafnosc = NA_real_, zniekszt_rozkladu = NA_real_
      )
    } else {
      p_oryg <- prop.table(table(baza[[zmienna]]))
      p_imp  <- prop.table(table(pelna[[zmienna]]))
      lista_metod[[m]] <- tibble(
        zmienna = zmienna, procent_ukrytych = proc * 100,
        powtorzenie = powtorzenie, metoda = m,
        RMSE = NA_real_, obciazenie = NA_real_,
        trafnosc = mean(as.character(uzupelnione) == as.character(prawda)),
        # Połowa sumy bezwzględnych różnic udziałów kategorii (0 = brak zmian)
        zniekszt_rozkladu = 0.5 * sum(abs(p_oryg - p_imp))
      )
    }
  }
  
  bind_rows(lista_metod)
}

# -----------------------------------------------------------------------------
# KROK 5b. Uruchomienie eksperymentów
# -----------------------------------------------------------------------------
zmienne_liczbowe     <- c("build_year", "floor", "college_distance")
zmienne_kategoryczne <- c("building_material", "type")

siatka <- expand_grid(
  zmienna = c(zmienne_liczbowe, zmienne_kategoryczne),
  proc = PROCENTY,
  powtorzenie = seq_len(N_POWTORZEN)
)

cat("Liczba eksperymentów:", nrow(siatka), "- to może potrwać kilka minut...\n")

# ZMIANA: pętla for + bind_rows() zamiast purrr::pmap_dfr().
# Pętla przechodzi po kolejnych wierszach siatki (zmienna, % ukrytych,
# powtórzenie), uruchamia jeden eksperyment i zapisuje wynik na liście.
lista_wynikow <- list()
for (i in seq_len(nrow(siatka))) {
  z  <- siatka$zmienna[i]
  p  <- siatka$proc[i]
  pw <- siatka$powtorzenie[i]
  cat("  ", z, "| ukryte:", p * 100, "% | powtórzenie", pw, "\n")
  lista_wynikow[[i]] <- jeden_eksperyment(z, p, pw)
}
wyniki_surowe <- bind_rows(lista_wynikow)

# Uśrednienie po powtórzeniach
simulation_results <- wyniki_surowe %>%
  group_by(zmienna, procent_ukrytych, metoda) %>%
  summarize(across(c(RMSE, obciazenie, trafnosc, zniekszt_rozkladu),
                   ~ round(mean(.x), 4)),
            .groups = "drop")

print(simulation_results, n = 40)
write_csv(simulation_results, "output/tables/simulation_results.csv")


# -----------------------------------------------------------------------------
# KROK 6. Wykresy porównawcze
# -----------------------------------------------------------------------------
# Dwa wykresy słupkowe (10% i 30% ukrytych wartości obok siebie).
# Motyw, kolory i funkcja liczba_z_przecinkiem() pochodzą z 00_styl_wykresow.R.
etykiety_metod <- c(srednia_lub_dominanta = "Średnia / dominanta",
                    hotdeck               = "Hot-deck",
                    mice                  = "MICE (PMM / regresja)")
kolory_metod <- c("Średnia / dominanta"   = KOLOR_NEUTR,
                  "Hot-deck"              = KOLOR_DRUGI,
                  "MICE (PMM / regresja)" = KOLOR_GLOWNY)
etykiety_zmiennych <- c(build_year        = "Rok budowy (lata)",
                        floor             = "Piętro",
                        college_distance  = "Odległość do uczelni (km)",
                        building_material = "Materiał budynku",
                        type              = "Typ budynku")

# 6a) Zmienne liczbowe: RMSE (im mniej, tym lepiej), wartości nad słupkami
wykres_rmse <- simulation_results %>%
  filter(zmienna %in% zmienne_liczbowe) %>%
  mutate(metoda  = factor(etykiety_metod[metoda], levels = etykiety_metod),
         zmienna = factor(etykiety_zmiennych[zmienna],
                          levels = etykiety_zmiennych[zmienne_liczbowe]),
         procent = paste0(procent_ukrytych, "% ukrytych")) %>%
  ggplot(aes(x = procent, y = RMSE, fill = metoda)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  geom_text(aes(label = liczba_z_przecinkiem(RMSE)),
            position = position_dodge(width = 0.85), vjust = -0.5, size = 4.3) +
  facet_wrap(~ zmienna, scales = "free_y") +
  scale_y_continuous(labels = os_dziesietne,
                     expand = expansion(mult = c(0, 0.12))) +
  scale_fill_manual(values = kolory_metod) +
  labs(x = NULL, y = "RMSE (im mniej, tym lepiej)", fill = NULL) +
  motyw_raportu

print(wykres_rmse)
ggsave("output/figures/symulacja_rmse.png", wykres_rmse,
       width = 11, height = 5.2, dpi = 150, bg = "white")

# 6b) Zmienne kategoryczne: odsetek trafnie odtworzonych kategorii.
#     Zniekształcenie rozkładu kategorii jest w tabeli simulation_results.
wykres_trafnosc <- simulation_results %>%
  filter(zmienna %in% zmienne_kategoryczne) %>%
  mutate(metoda  = factor(etykiety_metod[metoda], levels = etykiety_metod),
         zmienna = factor(etykiety_zmiennych[zmienna],
                          levels = etykiety_zmiennych[zmienne_kategoryczne]),
         procent = paste0(procent_ukrytych, "% ukrytych")) %>%
  ggplot(aes(x = procent, y = trafnosc * 100, fill = metoda)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  geom_text(aes(label = paste0(round(trafnosc * 100), "%")),
            position = position_dodge(width = 0.85), vjust = -0.5, size = 4.3) +
  facet_wrap(~ zmienna) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.03))) +
  scale_fill_manual(values = kolory_metod) +
  labs(x = NULL, y = "Trafnie odtworzone kategorie", fill = NULL) +
  motyw_raportu

print(wykres_trafnosc)
ggsave("output/figures/symulacja_kategoryczne.png", wykres_trafnosc,
       width = 10, height = 5.2, dpi = 150, bg = "white")


# -----------------------------------------------------------------------------
# KROK 7. Wnioski do raportu (uzupełnia Agata po obejrzeniu wyników)
# -----------------------------------------------------------------------------
# Zalecenie: dla każdego typu zmiennej wskaż metodę najlepszą wg RMSE
# (liczbowe) lub trafności i zniekształcenia rozkładu (kategoryczne), pamiętając,
# że sama miara RMSE nie wystarcza - ważne są także rozkłady i zmienność.
# Uwaga: średnia/dominanta wygrywa pod względem RMSE i trafności tylko dlatego,
# że "zgaduje" wartość środkową (sd = 0, zniekształcony rozkład kategorii).
#
# ZMIANA: punkt odniesienia dla metod losujących (PMM, hot-deck). Metoda, która
# losuje wartość, ma z konstrukcji wyższe RMSE niż średnia: losowanie bez żadnej
# informacji daje RMSE ok. sqrt(2) * sd, a średnia ok. sd. Siłę predyktorów
# oceniamy więc, porównując RMSE PMM z sqrt(2) * RMSE średniej.
simulation_results %>%
  filter(zmienna %in% zmienne_liczbowe) %>%
  group_by(zmienna, procent_ukrytych) %>%
  summarize(RMSE_srednia     = RMSE[metoda == "srednia_lub_dominanta"],
            RMSE_bez_informacji = sqrt(2) * RMSE_srednia,
            RMSE_PMM         = RMSE[metoda == "mice"],
            RMSE_hotdeck     = RMSE[metoda == "hotdeck"],
            .groups = "drop")

# Poniżej zestawienie najlepszych metod wg RMSE / trafności:
simulation_results %>%
  filter(zmienna %in% zmienne_liczbowe) %>%
  group_by(zmienna, procent_ukrytych) %>%
  slice_min(RMSE, n = 1) %>%
  select(zmienna, procent_ukrytych, najlepsza_wg_RMSE = metoda, RMSE)

simulation_results %>%
  filter(zmienna %in% zmienne_kategoryczne) %>%
  group_by(zmienna, procent_ukrytych) %>%
  slice_max(trafnosc, n = 1) %>%
  select(zmienna, procent_ukrytych, najlepsza_wg_trafnosci = metoda, trafnosc)