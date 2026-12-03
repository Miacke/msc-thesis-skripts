# ============================================================
# 06_1_spatial_autocorrelation.R
# ============================================================
# Beschreibung:
#   - Überprüfung der räumlichen Autokorrelation
#   Abgeleitet von 06_spatial_autocorrelation Trägt der Tatsache Rechnung, dass mit den ursprünglichen Zellgrössen die Penetrationsrate technisch nicht zuverlässig berechnet wird (zu wenige Returns pro Zelle)

#
# Input:
#   - .Rds-files aus 04_calculate_statistics
#
# Output:
#   - Tabellen mit Werten (Ausmass und Signifikanz) der räumlichen Autokorrelation
#
# Autor:       Mirco Ackermann
# Datum:       19.10.2026
# Projekt:     UNIGIS MasterThesis
#
# Nutzung generativer KI bei der Erstellung dieses Skripts:
#   - Bei der Entwicklung dieser Skripts wurde generative KI (Claude, Anthropic, Opus 4.8) unterstützend eingesetzt
#   - Der Einsatz betraf die Fehlersuche (Debugging) sowie die Klärung von Funktionialität und allfälliger Besonderheiten einzelner Funktionen
#   - Darüber hinaus wurde die KI als Dialogpartner beim Brainstorming unterstützend eingesetzt
#   - Von der KI generierte Vorschläge, welche mindestens in Ansätzen in das Skript einflossen, sind allesamt vom Autor geprüft, vollständig verstanden und in dessen Verantwortung 
# ============================================================

library(spdep)
library(lubridate)
library(dplyr)
library(sf)

start_time <- now()
print(paste0("Start: ", start_time))

# ============================================================
# Pfade setzen
# ============================================================

rds_folders <- c(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_1_calculate_statistics\01_inside_flightlines)", 
  r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_1_calculate_statistics\02_outside_flightlines)")

save_folder <- c(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\06_1_spatial_autocorrelation)")

# ============================================================
# Berechnung
# ============================================================


for (folder in rds_folders){
  
  mr_df_allareas <- data.frame()
  
  # RDS-Files auflisten
  rds_files <- list.files(folder , pattern = "\\.rds$", full.names = TRUE)
  
  # Methode (innerhalb/ausserhalb Fluglinien) angeben
  if(basename(folder) == "01_inside_flightlines"){
    method <- "innerhalb"
  } else {
    method <- "ausserhalb"
  }
  
  for (file_path in rds_files){
    start_time_loop <- now()
    print(paste0("Start mit ", basename(file_path), ": ", start_time_loop))

    # rds-File einlesen
    file <- readRDS(file_path)

    # --------------------------------------------------------
    # Test vorbereiten: faktor bauen, nachbaren bestimmen
    
    cat("Definiere Nachbaren...")
    
    # Distanz für Nachbarschaftsbeziehung anhand Zellengrösse bestimmen (ca. 1.1x grösser als die Seitenlänge einer Zelle)
    file_name <- tools::file_path_sans_ext(basename(file_path))
    parts <- strsplit(file_name, "_")[[1]]
    sa <- parts[1]
    cell_size <- switch(parts[length(parts)], "25" = 25, "15" = 15, "5" = 5)
    nb_distance <- 1.1 * cell_size  # max. 4 Nachbaren pro Zelle (Methode: Rook)
    
    # Nachbarschaftsbeziehungen berechnen
    centroid <- st_centroid(st_geometry(file))  # Zentroide bestimmen (Workaround, da Funktion mit Polygonen bei vielen Zellen lange dauert)
    nb <- dnearneigh(centroid, 0, nb_distance)  # Nachbaren bestimmen mit Distanz um Zentroid -> Nachbaren innerhalb 1.1-facher zellengrösse: max. 4
    
    # --------------------------------------------------------
    # Global Moran's I für Penetrationsrate
    
    cat("...berechne Moran's I...\n")
    
    # Vektor für die zu untersuchende Spalte erstellen
    pr_difference <- file$pr_cminusp_diff
    
    lw1 <- nb2listw(nb, style = "W", zero.policy = TRUE)  # Räumliche Gewichte für Nachbaren, style: W berücksichtigt Randzellen
    
    # Berechnung des Moran's I. na.action filtert NA-Werte heraus und wendet dies auch auf die Liste mit den Gewichten/Nachbarn an
    moran_result <- moran.test(pr_difference, lw1, alternative = "two.sided", na.action = na.omit, zero.policy = TRUE)
    
    # Werte in dataframe speichern
    mr_df <- data.frame(
      grid = file_name,
      method = method,
      morans_index = moran_result$estimate[[1]],
      morans_z = moran_result$statistic[[1]],
      n = sum(!is.na(pr_difference)),
      morans_pvalue = moran_result$p.value
    )
    
    # als RDS-File abspeichern und "allareas"-df erweitern
    saveRDS(mr_df, file.path(save_folder, paste0(method, "_", file_name, "_mr.rds")))
    mr_df_allareas <- rbind(mr_df_allareas, mr_df)
    
    print(paste0("...fertig mit ", basename(file_path), " in ", round(as.numeric(difftime(now(), start_time_loop, units = "mins")), 2), " min"))
    
  }
  
  # "allareas"-dataframe speichern
  saveRDS(mr_df_allareas, file.path(save_folder, paste0(method, "_mr_allareas.rds")))
  write.table(mr_df_allareas, file.path(save_folder, paste0(method, "_mr_allareas.csv")), sep = ";", dec = ".", row.names = FALSE, na = "")
  
}

print(paste0("...fertig in ", round(as.numeric(difftime(now(), start_time, units = "mins")), 2), " min"))
