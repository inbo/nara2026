library(dplyr)
library(readr)
library(purrr)

# 1. Definieer de hoofdmap
base_path <- "C:/R/NARA2026/scenarios"

# 2. Zoek automatisch alle 'resultaten_vermeden_erosie.csv' en 'resultaten_lu.csv'-bestanden in de submappen 
bestanden <- list.files(
  path = base_path,
  pattern = "^(resultaten_vermeden_erosie|resultaten_lu)\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

# Check of alle 12 bestanden worden gevonden
print(bestanden)

# 3. Lees alles in en plak het onder elkaar
tabel_totaal <- bestanden |>
  map(read_csv2) |>
  list_rbind()

# 4. Schrijf weg
write.csv2(
  tabel_totaal,
  file.path(base_path, "resultaten_totaal.csv"),
  row.names = FALSE
)
