# Analiza cen ofertowych mieszkań w największych miastach Polski

Projekt zespołowy na przedmiot **Analiza danych w R**.

**Autorzy:** Nina, Paweł, Agata

**Raport online:** _link do opublikowanego raportu (RPubs / Posit Connect Cloud / Netlify) zostanie dodany po publikacji_

## Opis projektu

Celem projektu jest kompletna i powtarzalna analiza danych w języku R na przykładzie ogłoszeń sprzedaży mieszkań w Polsce. Analiza obejmuje cały proces: przygotowanie i oczyszczenie danych, ocenę i uzupełnienie braków, wizualizację i analizę opisową oraz wnioskowanie statystyczne dotyczące cen ofertowych.

Pytania badawcze:

1. Jak kształtują się ceny ofertowe mieszkań (łącznie i w przeliczeniu na m²) w poszczególnych miastach?
2. Które cechy mieszkania, budynku i lokalizacji wiążą się z ceną ofertową?
3. Jak duże i jakiego rodzaju są braki danych oraz jak sposób ich uzupełnienia wpływa na wyniki analizy?

## Dane

Zbiór `data/apartments_pl_2024_01.csv` pochodzi z serwisu Kaggle (*Apartment Prices in Poland*). Zawiera ogłoszenia sprzedaży mieszkań w 15 największych miastach Polski ze stycznia 2024 roku. Jednostką obserwacji jest pojedyncze ogłoszenie, a zmienną objaśnianą cena ofertowa (`price`). Są to ceny z ogłoszeń, a nie ceny transakcyjne.

## Struktura repozytorium

```
.
├── 00_styl_wykresow.R          # wspólny styl wykresów (kolory, motyw ggplot2)
├── 01_wrangling_cleaning.R     # data wrangling i data cleansing
├── 02_missing_analysis.R       # analiza braków danych i porównanie metod imputacji
├── 03_imputation.R             # końcowa imputacja (MICE)
├── 04_eda_wizualizacje.R       # wizualizacja i analiza opisowa
├── README.md                   # opis projektu (ten plik)
├── Markdown_1.Rmd              # raport R Markdown
├── Projekt_zespolowy.Rproj     # projekt RStudio
├── data/
│   ├── apartments_pl_2024_01.csv   # dane surowe
│   └── processed/                  # dane po kolejnych etapach (pliki .rds)
└── output/
    ├── figures/                # wykresy (.png)
    └── tables/                 # tabele wynikowe (.csv)
```

Pliki pośrednie w `data/processed/`:

| Plik | Powstaje w | Zawartość |
|---|---|---|
| `data_std.rds` | 01 | dane po standaryzacji nazw i typów |
| `data_clean.rds` | 01 | dane po czyszczeniu (bez duplikatów, z oznaczeniami) |
| `mice_object.rds` | 03 | obiekt `mids` z pakietu `mice` zawierający 5 zbiorów uzupełnionych; na nich opiera się wnioskowanie statystyczne (wyniki łączone regułami Rubina) |
| `data_imputed.rds` | 03 | jeden pomocniczy zbiór uzupełniony (do podglądu i prostych zestawień) |

## Wymagania

- R (wersja 4.3 lub nowsza) i RStudio
- pakiety: `tidyverse`, `knitr`, `rmarkdown`, `validate`, `errorlocate`, `dlookr`, `naniar`, `VIM`, `mice`, `ggmice`

```r
install.packages(c("tidyverse", "knitr", "rmarkdown", "validate", "errorlocate",
                   "dlookr", "naniar", "VIM", "mice", "ggmice"))
```

## Jak odtworzyć analizę

1. Otwórz `Projekt_zespolowy.Rproj` w RStudio, aby katalogiem roboczym był katalog główny repozytorium (wszystkie ścieżki w skryptach są względne).
2. Uruchom skrypty w kolejności:
   1. `01_wrangling_cleaning.R` (wczytuje dane surowe z `data/apartments_pl_2024_01.csv`),
   2. `02_missing_analysis.R`,
   3. `03_imputation.R`,
   4. `04_eda_wizualizacje.R`.

   Plik `00_styl_wykresow.R` nie wymaga osobnego uruchamiania: skrypty wczytują go poleceniem `source()`. Skrypt 01 należy uruchamiać od początku (krok 0), ponieważ tam tworzony jest rejestr zmian.
3. Otwórz `Markdown_1.Rmd` i kliknij **Knit** (lub wykonaj `rmarkdown::render("Markdown_1.Rmd")`). Raport nie powtarza obliczeń, tylko wczytuje wyniki zapisane przez skrypty w `data/processed/` i `output/`. Ponieważ wyniki są zapisane w repozytorium, raport można wygenerować również bez ponownego uruchamiania skryptów.

## Zawartość raportu

1. Wprowadzenie
2. Data wrangling i data cleansing
3. Braki danych i imputacja
4. Wizualizacja i analiza opisowa
5. Wnioskowanie statystyczne (testy statystyczne i model regresji)
6. Podsumowanie i wnioski końcowe

## Praca zespołowa

### Podział pracy

| Osoba | Zakres |
|---|---|
| **Nina** (liderka) | skrypty 01–03 (przygotowane wspólnie przez zespół jako baza projektu), README, rozdział 4 (wizualizacja i analiza opisowa, skrypt `04_eda_wizualizacje.R`), przegląd kodu i scalanie pull requestów, publikacja raportu |
| **Paweł** | rozdział 5 (testy statystyczne i model regresji), poprawka ścieżki wczytywania danych w skrypcie 01 |
| **Agata** | wnioski z rozdziału 3 (podrozdział 3.9), rozdział 6 (podsumowanie i wnioski końcowe) |

### Sposób pracy z Git i GitHub

1. Każdy członek zespołu pracuje na własnej gałęzi (`Nina`, `Pawel`, `Agata`) i regularnie zapisuje postępy w commitach.
2. Gotową część zespół zgłasza jako pull request do gałęzi `main`.
3. Liderka przegląda zmiany (code review) i scala pull request do `main`.
4. Przed rozpoczęciem nowej części każdy aktualizuje swoją gałąź o najnowszy stan `main`.

Historia zmian jest dostępna w zakładce *Commits*, a przebieg przeglądów w zakładce *Pull requests*.
