# ============================================================
# 06_spatial_autocorrelation.R
# ============================================================
# Beschreibung:
#   - Überprüfung der räumlichen Autokorrelation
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
library(dbscan)
library(dplyr)
library(sf)

start_time <- now()
print(paste0("Start: ", start_time))

# ============================================================
# Pfade setzen
# ============================================================

rds_folders <- c(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\01_inside_flightlines)", 
  r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\02_outside_flightlines)")

save_folder <- c(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\06_spatial_autocorrelation)")

# ============================================================
# Berechnung
# ============================================================


for (folder in rds_folders){
  
  jc_df_allareas <- data.frame()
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
    # Faktor für joincount.multi
    fx <- factor(file$gh_change)
    
    # Distanz für Nachbarschaftsbeziehung anhand Zellengrösse bestimmen (ca. 1.1x grösser als die Seitenlänge einer Zelle)
    file_name <- tools::file_path_sans_ext(basename(file_path))
    parts <- strsplit(file_name, "_")[[1]]
    sa <- parts[1]
    cell_size <- switch(parts[length(parts)], "05" = 0.5, "1" = 1, "5" = 5)
    nb_distance <- 1.1 * cell_size  # max. 4 Nachbaren pro Zelle (Methode: Rook)
    
    # Nachbarschaftsbeziehungen berechnen
    centroid <- st_centroid(st_geometry(file))  # Zentroide bestimmen (Workaround, da Funktion mit Polygonen bei vielen Zellen lange dauert)
    nb <- dnearneigh(centroid, 0, nb_distance)  # Nachbaren bestimmen mit Distanz um Zentroid -> Nachbaren innerhalb 1.1-facher zellengrösse: max. 4
    lw <- nb2listw(nb, style = "B", zero.policy = TRUE)  # Räumliche Gewichte für Nachbarn, binär
    
    # join count überspringen, wenn alle zellen einen bodenpunkt enthalten
    if (nlevels(fx) < 2){  # Bei grösseren Zellgrössen, kann es sein, dass alle Zellen in jedem Fall getroffen werden, dies würde später einen fehler erzeugen
      print(paste0(basename(file_path), ": nur Kategorie '", levels(fx), "', Join-Count übersprungen"))
    } else{

      # --------------------------------------------------------
      # Join-Count Statistik für "groundhit"
      
      cat("...berechne Join Count...")
      
      # joincount statistik berechnen
      jc <- joincount.multi(fx, lw, zero.policy = TRUE)  # Berechnung der Join-Count Statistik für mehrere Kategorien (a/b/c/d)
      
      # p-values berechnen und Werte in dataframe speichern
      z <- jc[, "z-value"]  # z-Werte
      jc_df <- data.frame(
        grid = file_name,
        method = method,
        joins = rownames(jc),
        observed = jc[, "Joincount"],  # Anzahl Beobachtungen
        expected = jc[, "Expected"],  # erwartete Beobachtungen
        ratio = jc[, "Joincount"] / jc[, "Expected"],  # Effektgrösse
        z = z,  # Z-Wert
        p_value = 2 * pnorm(-abs(z))  # P-Wert
      )
      
      # als RDS-File abspeichern und "allareas"-df erweitern
      saveRDS(jc_df, file.path(save_folder, paste0(method, "_", file_name, "_jc.rds")))
      jc_df_allareas <- rbind(jc_df_allareas, jc_df)
    }
    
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
  saveRDS(jc_df_allareas, file.path(save_folder, paste0(method, "_jc_allareas.rds")))
  saveRDS(mr_df_allareas, file.path(save_folder, paste0(method, "_mr_allareas.rds")))
  
}

print(paste0("...fertig in ", round(as.numeric(difftime(now(), start_time, units = "mins")), 2), " min"))
