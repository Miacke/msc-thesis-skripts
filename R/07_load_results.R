# ============================================================
# 07_load_results.R
# ============================================================
# Beschreibung:
#   - Lädt Resultate. Skript dient der manuellen und explorativen Auswertung 
#
# Input:
#   - Ordner mit Resultaten
#
# Output:
#   - 
#
# Autor:       Mirco Ackermann
# Datum:       06.11.2026
# Projekt:     UNIGIS MasterThesis
#
# Nutzung generativer KI bei der Erstellung dieses Skripts:
#   - Bei der Entwicklung dieser Skripts wurde generative KI (Claude, Anthropic, Opus 4.8) unterstützend eingesetzt
#   - Der Einsatz betraf die Fehlersuche (Debugging) sowie die Klärung von Funktionialität und allfälliger Besonderheiten einzelner Funktionen
#   - Darüber hinaus wurde die KI als Dialogpartner beim Brainstorming unterstützend eingesetzt
#   - Von der KI generierte Vorschläge, welche mindestens in Ansätzen in das Skript einflossen, sind allesamt vom Autor geprüft, vollständig verstanden und in dessen Verantwortung 
# ============================================================

library(dplyr)
library(sf)

# Ordnerpfade festlegen

inside_calc_stat_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\01_inside_flightlines)"
outside_calc_stat_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\02_outside_flightlines)"
stat_ana_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\05_gebietsmetriken)"
spatcorr_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\06_spatial_autocorrelation)"

# Ergebnisse laden
ins_stat_df <- readRDS(file.path(stat_ana_folder, "innerhalb_stat_df.rds"))
ots_stat_df <- readRDS(file.path(stat_ana_folder, "ausserhalb_stat_df.rds"))
rds_folders <- c(inside_calc_stat_folder, outside_calc_stat_folder)

n_df <- data.frame()
for (folder in rds_folders){
  for (file_path in list.files(folder, pattern = "\\.rds$", full.names = TRUE)){
    file <- st_drop_geometry(readRDS(file_path))
    n_df <- rbind(n_df, data.frame(
      folder   = basename(folder),
      grid     = basename(file_path),
      n_full   = nrow(file),
      n_equalpointdensity = sum(file$parallel_pointdensity == file$cross_pointdensity, na.rm = TRUE),
      n_equaldistance     = sum(abs(file$distance_cminusp_diff) <= 5, na.rm = TRUE)
    ))
  }
}

write.table(n_df, file.path(stat_ana_folder, "n_cells_stratification.csv"), sep = ";", dec = ".", row.names = FALSE, na = "")

# Spatial Autocorrelation

jc_in <- readRDS(file.path(spatcorr_folder, "innerhalb_jc_allareas.rds"))
jc_out <- readRDS(file.path(spatcorr_folder, "ausserhalb_jc_allareas.rds"))

jc_in |> filter(observed == 0) |> select(grid, expected) |> summarise(mean_expected = mean(expected))
jc_out |> filter(observed == 0) |> select(grid, expected) |> summarise(mean_expected = mean(expected))


jc_in |> filter(joins %in% c("c:a", "b:a"), ratio < 1, observed > 0) |>
  select(grid) |> distinct(grid)
jc_out |> filter(joins %in% c("c:a", "b:a"), ratio > 1, observed > 0) |>
  select(grid) |> distinct(grid)

write.table(jc_in, file.path(spatcorr_folder, "jc_in.csv"), sep = ";", dec = ".", row.names = FALSE, na = "")
write.table(jc_out, file.path(spatcorr_folder, "jc_out.csv"), sep = ";", dec = ".", row.names = FALSE, na = "")

# ============================================================
# Fluglinien pro Untersuchungsgebiet einzeln bewerten

folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\02_outside_flightlines)"
files  <- list.files(folder, pattern = "\\.rds$", full.names = TRUE)

line_df <- do.call(rbind, lapply(files, function(fp) {
  g <- st_drop_geometry(readRDS(fp))
  lines <- sub("_groundhit$", "", grep("^L.*_groundhit$", names(g), value = TRUE))
  
  do.call(rbind, lapply(lines, function(l) {
    gh  <- g[[paste0(l, "_groundhit")]]
    ngp <- g[[paste0(l, "_n_gp")]]
    nlr <- g[[paste0(l, "_n_lr")]]
    pr  <- ifelse(nlr > 0, ngp / nlr, NA)
    
    data.frame(
      grid            = tools::file_path_sans_ext(basename(fp)),
      line            = sub("^L", "", l),
      n_cells         = nrow(g),            # Zellen im Raster
      n_cells_lr      = sum(nlr > 0),       # Zellen mit mind. einem Last Return dieser Linie
      n_cells_gh      = sum(gh),            # Zellen mit Bodentreffer
      share_gh        = mean(gh),           # Anteil Zellen mit Bodentreffer
      n_groundpoints  = sum(ngp),           # Anzahl Bodenpunkte total
      pr_mean         = mean(pr, na.rm = TRUE),  # mittlere Penetrationsrate pro Zelle
      pr_total        = sum(ngp) / sum(nlr)      # Bodenpunkte / Last Returns über alle Zellen
    )
  }))
}))

write.table(line_df, file.path(folder, "ausserhalb_line_metrics.csv"),
            sep = ";", dec = ".", row.names = FALSE, na = "")

# ============================================================

folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\01_inside_flightlines)"
files  <- list.files(folder, pattern = "\\.rds$", full.names = TRUE)

stats <- function(x) c(mean = mean(x), q25 = unname(quantile(x, 0.25)), q75 = unname(quantile(x, 0.75)))

cell_df <- do.call(rbind, lapply(files, function(fp) {
  g  <- st_drop_geometry(readRDS(fp))
  lr <- stats(unlist(g[grep("^L.*_n_lr$", names(g))]))
  gp <- stats(unlist(g[grep("^L.*_n_gp$", names(g))]))
  data.frame(
    grid = tools::file_path_sans_ext(basename(fp)),
    lr_mean = lr["mean"], lr_q25 = lr["q25"], lr_q75 = lr["q75"],
    gp_mean = gp["mean"], gp_q25 = gp["q25"], gp_q75 = gp["q75"],
    row.names = NULL
  )
}))

write.table(cell_df, file.path(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\05_gebietsmetriken)", "lr_gp_percell_inside.csv"), sep = ";", dec = ".", row.names = FALSE, na = "")

folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\02_outside_flightlines)"
files  <- list.files(folder, pattern = "\\.rds$", full.names = TRUE)

stats <- function(x) c(mean = mean(x), q25 = unname(quantile(x, 0.25)), q75 = unname(quantile(x, 0.75)))

cell_df <- do.call(rbind, lapply(files, function(fp) {
  g  <- st_drop_geometry(readRDS(fp))
  lr <- stats(unlist(g[grep("^L.*_n_lr$", names(g))]))
  gp <- stats(unlist(g[grep("^L.*_n_gp$", names(g))]))
  data.frame(
    grid = tools::file_path_sans_ext(basename(fp)),
    lr_mean = lr["mean"], lr_q25 = lr["q25"], lr_q75 = lr["q75"],
    gp_mean = gp["mean"], gp_q25 = gp["q25"], gp_q75 = gp["q75"],
    row.names = NULL
  )
}))

write.table(cell_df, file.path(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\05_gebietsmetriken)", "lr_gh_percell_outside.csv"), sep = ";", dec = ".", row.names = FALSE, na = "")
