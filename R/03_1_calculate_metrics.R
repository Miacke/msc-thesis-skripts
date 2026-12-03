# ============================================================
# 03_1_calculate_metrics.R
# ============================================================
# Beschreibung:
#   Füllt Untersuchungsgebiete mit Rasterzellen, Berechnet ob eine Rasterzelle ein Punkt enthält. Gibt data.frame aus mit Geometrie und spalten bei welcher Linienkombination ein Bodenpunkt getroffen wurde und bei welcher nicht.
#   Abgeleitet von 03_calculate_metrics.R. Trägt der Tatsache Rechnung, dass mit den ursprünglichen Zellgrössen die Penetrationsrate technisch nicht zuverlässig berechnet wird (zu wenige Returns pro Zelle)
#
# Input:
#   - Untersuchungsgebiete
#   - Pfade der LAS-Files
#
# Output:
#   - Rasterzellen innerhalb Untersuchungsgebieten mit div. Metriken
#
# Autor:       Mirco Ackermann
# Datum:       03.12.2026
# Projekt:     UNIGIS MasterThesis
#
# Nutzung generativer KI bei der Erstellung dieses Skripts:
#   - Bei der Entwicklung dieser Skripts wurde generative KI (Claude, Anthropic, Opus 4.8) unterstützend eingesetzt
#   - Der Einsatz betraf die Fehlersuche (Debugging) sowie die Klärung von Funktionialität und allfälliger Besonderheiten einzelner Funktionen
#   - Darüber hinaus wurde die KI als Dialogpartner beim Brainstorming unterstützend eingesetzt
#   - Von der KI generierte Vorschläge, welche mindestens in Ansätzen in das Skript einflossen, sind allesamt vom Autor geprüft, vollständig verstanden und in dessen Verantwortung 
# ============================================================

library(sf)
library(spatialEco)
library(lidR)
library(lubridate)
library(dplyr)

options(lidR.progress = FALSE)
rm(list = ls())
gc()
start_time <- now()
print(paste0("Start: ", start_time))

# =============================================================
# pfade setzen
# =============================================================

# Untersuchungsgebiete
survey_area_fgdb_path <- r"(A:\11_MasterThesis\01_DefStruktur\02_Data\02_Survey_areas\SURVEY_AREA_MSCTHESIS.gdb)"
survey_area_fcname <- "survey_area_final_outsideflightlines"
survey_area <- st_read(survey_area_fgdb_path, layer = survey_area_fcname)

# LAZ-Files
laz_parent_folder <- r"(A:\11_MasterThesis\01_DefStruktur\02_Data\03_ALS-Data\BEV_Data_02\02_outside_flightlines)"

# output folder
output_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\03_1_calculate_metrics\02_outside_flightlines)"

# Fluglinien
flightlines <- st_read(survey_area_fgdb_path, layer = "Fluglinien")

# =============================================================
# Funktionen
# =============================================================

calc_line_metrics <- function(las,grid,column_prefix,cellsize){
  
  # metriken pro polygon berechnen und in sf-Objekt (pm) speichern 
  pm <- polygon_metrics(las, ~list(
    sa_min = min(ScanAngle),
    sa_max = max(ScanAngle),
    n = length(Z),
    n_gp = sum(Classification == 2L & ReturnNumber == NumberOfReturns),
    n_lr = sum(ReturnNumber == NumberOfReturns)  # Anzahl last returns wo Anzahl Returns = Returnnummer
  ), geometry = grid)
  
  
  pm$n[is.na(pm$n)] <- 0  # NA zu 0
  pm$n_gp[is.na(pm$n_gp)] <- 0
  pm$n_lr[is.na(pm$n_lr)] <- 0
  
  grid[[paste0(column_prefix, "_sa_min")]] <- pm$sa_min
  grid[[paste0(column_prefix, "_sa_max")]] <- pm$sa_max
  grid[[paste0(column_prefix, "_density")]] <- pm$n / (cellsize^2)
  grid[[paste0(column_prefix, "_groundhit")]] <- pm$n_gp > 0
  grid[[paste0(column_prefix, "_n_gp")]] <- pm$n_gp
  grid[[paste0(column_prefix, "_n_lr")]] <- pm$n_lr
  
  
  return(grid)
}

calc_penetration_rate <- function(grid, line_string, column_prefix){
  # Berechnet Penetrationsrate mit Daten, welche im grid abgelegt sind
  l <- strsplit(line_string, ",")[[1]]
  
  nlr <- grid[[paste0("L", l[1], "_n_lr")]] + grid[[paste0("L", l[2], "_n_lr")]]
  ngp <- grid[[paste0("L", l[1], "_n_gp")]] + grid[[paste0("L", l[2], "_n_gp")]]
  
  grid[[paste0(column_prefix, "_pr")]] <- ifelse(nlr > 0, ngp / nlr, NA_real_)
  return(grid)
}

# =============================================================
# Gitterzellen für Untersuchungsgebiete erstellen
# =============================================================

for (i in survey_area$SA_Nr){

  start_time_loop <- now()
  print("----------------------------------------------------------------------------------------------------------------------")
  print(paste0("Start bei Gebiet Nr.", i))
  
  # Check ob Ordner überhaupt existiert
  if (!file.exists(file.path(laz_parent_folder, i))){
    print(paste0("Ordner ", file.path(laz_parent_folder, i), " existiert nicht. Berechnungen für dieses Gebiet übersprungen"))
    next
  }
  
  # Nach Programmabbruch muss folgender Code angepasst ggf. an einer bestimmten Stelle eingesetzt werden
  # if (i != 7){
  #   print(paste0("Gebiet Nr.", i, " übersprungen"))
  #   next
  # }
  
  
  current_survey_area <- dplyr::filter(survey_area, SA_Nr == i)
  start_time_grid <- now()
  # Gitter bilden (ergibt sfc-objekt -> reine Geometrie, ohne Attributentabelle)
  grid_5_sfc <- st_make_grid(current_survey_area, cellsize = 5)
  grid_15_sfc <- st_make_grid(current_survey_area, cellsize = 15)  
  grid_25_sfc <- st_make_grid(current_survey_area, cellsize = 25)


  # grid-Zellen selektieren die sich komplett in der survey_area befinden
  grid_5_sfc_selected <- spatial.select(current_survey_area, grid_5_sfc, predicate = "contains")
  grid_15_sfc_selected <- spatial.select(current_survey_area, grid_15_sfc, predicate = "contains")
  grid_25_sfc_selected <- spatial.select(current_survey_area, grid_25_sfc, predicate = "contains")
  
  # Umwandlung der Gitterzellen in sf-Objekte
  grid_5 <- st_sf(geometry = grid_5_sfc_selected)
  grid_15 <- st_sf(geometry = grid_15_sfc_selected)
  grid_25 <- st_sf(geometry = grid_25_sfc_selected)

  # Untersuchungsgebiet (i) jeder Zelle als neues Attribut zuweisen
  grid_5$SA_Nr <- current_survey_area$SA_Nr
  grid_15$SA_Nr <- current_survey_area$SA_Nr
  grid_25$SA_Nr <- current_survey_area$SA_Nr

  # Eindeutiger Zellenidentifikator als neues Attribut zuweisen: "[SA_Nr]_[Forlaufende Nummerierung der Zellen]"
  grid_5$ID <- paste0(current_survey_area$SA_Nr, "_", seq_len(nrow(grid_5)))
  grid_15$ID <- paste0(current_survey_area$SA_Nr, "_", seq_len(nrow(grid_15)))
  grid_25$ID <- paste0(current_survey_area$SA_Nr, "_", seq_len(nrow(grid_25)))
  
  # Zellzentren einmal pro Gebiet berechnen
  centroid_5 <- st_centroid(st_geometry(grid_5))
  centroid_15 <- st_centroid(st_geometry(grid_15))
  centroid_25 <- st_centroid(st_geometry(grid_25))

  print(paste("...Gitterzellen erstellt in", round(as.numeric(difftime(now(), start_time_grid, units = "mins")), 2), "min"))
  
  # =============================================================
  # pfade für Flugrichtungen setzen
  # =============================================================
  
  # Pfade für beide Ausrichtungen setzen
  dir_1_path <- file.path(laz_parent_folder, i, "Richtung_1")
  dir_2_path <- file.path(laz_parent_folder, i, "Richtung_2")
  
  direction_1_path <- list.files(dir_1_path, full.names = TRUE, pattern = "\\.laz$")
  direction_2_path <- list.files(dir_2_path, full.names = TRUE, pattern = "\\.laz$")
  
  # =============================================================
  # Berechnung der Metriken pro Fluglinie
  # =============================================================
  
  start_time_metrics <- now()
  for (fl in c(direction_1_path, direction_2_path)){
    
    # las file einer einzelnen linie einlesen
    las <- readALSLAS(fl)
    
    # str_bez herauslesen (eindeutig über alle fluglinien)
    line <- tools::file_path_sans_ext(basename(fl))
    
    grid_25 <- calc_line_metrics(las, grid_25, paste0("L", line), 25)
    grid_15  <- calc_line_metrics(las, grid_15,  paste0("L", line), 15)
    grid_5  <- calc_line_metrics(las, grid_5,  paste0("L", line), 5)
    rm(las); gc()
    
    # Abstand zur Fluglinie berechnen (da einzelne Zellen keine PUnkte haben und bei Scanangles dann NA steht)
    geom_line <- flightlines[flightlines$STR_BEZ == line, ]
    grid_25[[paste0("L", line, "_distance")]] <- as.numeric(st_distance(centroid_25, geom_line))
    grid_15[[paste0("L", line, "_distance")]]  <- as.numeric(st_distance(centroid_15,  geom_line))
    grid_5[[paste0("L", line, "_distance")]]  <- as.numeric(st_distance(centroid_5,  geom_line))
    
    print(paste("... polygon-metrics berechnet für Linie", fl, "in", round(as.numeric(difftime(now(), start_time_metrics, units = "mins")), 2), "min"))
  }
  

  # =============================================================
  # Pro Parallel und Kreuzflug Metriken berechnen
  # =============================================================
  
  # -------------------------------------------------------------
  # Parallelflüge
  start_time_parallel <- now()
  
  # fluglinienkombinationen für Parallelflüge
  p1_fl <- paste(tools::file_path_sans_ext(basename(direction_1_path)), collapse = ",")
  p2_fl <- paste(tools::file_path_sans_ext(basename(direction_2_path)), collapse = ",")
  
  # fluglinienkombinationen für parallelflüge ins grid schreiben
  grid_25$parallel_1_fl <- p1_fl
  grid_15$parallel_1_fl  <- p1_fl
  grid_5$parallel_1_fl  <- p1_fl
  grid_25$parallel_2_fl <- p2_fl
  grid_15$parallel_2_fl  <- p2_fl
  grid_5$parallel_2_fl  <- p2_fl
  
  # Penetrationsrate für parallelflüge berechnen und ins grid schreiben
  grid_25 <- calc_penetration_rate(grid_25, p1_fl, "parallel_1")
  grid_25 <- calc_penetration_rate(grid_25, p2_fl, "parallel_2")
  
  grid_15 <- calc_penetration_rate(grid_15, p1_fl, "parallel_1")
  grid_15 <- calc_penetration_rate(grid_15, p2_fl, "parallel_2")
  
  grid_5 <- calc_penetration_rate(grid_5, p1_fl, "parallel_1")
  grid_5 <- calc_penetration_rate(grid_5, p2_fl, "parallel_2")

  
  print(paste("Parallelflüge berechnet in", round(as.numeric(difftime(now(), start_time_parallel, units = "mins")), 2), "min"))
  
  # -------------------------------------------------------------
  # Kreuzlflüge
  start_time_cross <- now()
  counter_path_1 <- 0
  for (path_1 in direction_1_path){
    counter_path_1 <- counter_path_1 + 1
    counter_path_2 <- 0
    for (path_2 in direction_2_path){
      counter_path_2 <- counter_path_2 + 1
      
      # Kreuzpaar zusammenstellen
      cross <- c(path_1, path_2)
      
      # Fluglinienkombination ins grid schreiben
      cross_col <- paste0("cross_", counter_path_1, "_", counter_path_2)
      cross_fl <- paste(tools::file_path_sans_ext(basename(cross)), collapse = ",")
      grid_25[[paste0(cross_col, "_fl")]] <- cross_fl
      grid_15[[paste0(cross_col, "_fl")]]  <- cross_fl
      grid_5[[paste0(cross_col, "_fl")]]  <- cross_fl
      
      # Ground penetration berechnen
      grid_25 <- calc_penetration_rate(grid_25, cross_fl, cross_col)
      grid_15 <- calc_penetration_rate(grid_15, cross_fl, cross_col)
      grid_5 <- calc_penetration_rate(grid_5, cross_fl, cross_col)
    }
  }
  
  print(paste("Kreuzflüge berechnet", round(as.numeric(difftime(now(), start_time_cross, units = "mins")), 2), "min"))
  
  
  # =============================================================
  # Output pro Zellengrösse in data.frame schreiben
  # =============================================================
  
  # output file als data.frame speichern
  save(grid_25, file=file.path(output_folder, paste0(i, "_grid_25.Rda")))
  save(grid_15, file=file.path(output_folder, paste0(i, "_grid_15.Rda")))
  save(grid_5, file=file.path(output_folder, paste0(i, "_grid_5.Rda")))
  
  # Memory freigeben
  rm(grid_25, grid_15, grid_5, grid_5_sfc, grid_25_sfc, grid_15_sfc, grid_5_sfc_selected, grid_25_sfc_selected, grid_15_sfc_selected)
  gc()
  
  end_time_loop <- now()
  print(paste0("...fertig mit Gebiet Nr. ", i, " in ", round(as.numeric(difftime(end_time_loop, start_time_loop, units = "mins")), 2), " min"))
}

end_time <- now()
print(paste0("Endzeit: ", end_time))
print(paste0("Benötigte Zeit: ", round(as.numeric(difftime(end_time, start_time, units = "mins")), 2), " min"))
