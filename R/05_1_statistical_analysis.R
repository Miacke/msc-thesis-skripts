# ============================================================
# 05_1_statistical_analysis.R
# ============================================================
# Beschreibung:
#   - Statistische Auswertungen
#   Abgeleitet von 05_statistical_analysis. Trägt der Tatsache Rechnung, dass mit den ursprünglichen Zellgrössen die Penetrationsrate technisch nicht zuverlässig berechnet wird (zu wenige Returns pro Zelle)

#
# Input:
#   - .Rds-files aus 04_calculate_statistics
#
# Output:
#   - Grafiken und Tabelle mit zusammenfassenden Werten pro Untersuchungsgebiet.
#
# Autor:       Mirco Ackermann
# Datum:       25.09.2026
# Projekt:     UNIGIS MasterThesis
#
# Nutzung generativer KI bei der Erstellung dieses Skripts:
#   - Bei der Entwicklung dieser Skripts wurde generative KI (Claude, Anthropic, Opus 4.8) unterstützend eingesetzt
#   - Der Einsatz betraf die Fehlersuche (Debugging) sowie die Klärung von Funktionialität und allfälliger Besonderheiten einzelner Funktionen
#   - Darüber hinaus wurde die KI als Dialogpartner beim Brainstorming unterstützend eingesetzt
#   - Von der KI generierte Vorschläge, welche mindestens in Ansätzen in das Skript einflossen, sind allesamt vom Autor geprüft, vollständig verstanden und in dessen Verantwortung 
# ============================================================

library(sf)
library(dplyr)
library(lubridate)
library(ggplot2)

# ============================================================
# Berechnungen
# ============================================================

start_time <- now()
print(paste0("Start: ", start_time))

rds_folders <- c(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_1_calculate_statistics\01_inside_flightlines)", 
                 r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_1_calculate_statistics\02_outside_flightlines)")

save_folder <- c(r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\05_1_gebietsmetriken)")

graphic_folder <- r"(A:\11_MasterThesis\01_DefStruktur\04_Grafiken\03_Ergebnisse)"

sample_size <- 100  # Anzahl der Zellen die aus Grundgesamtheit gezogen werden soll
density_tolerance  <- 0.05  # gleiche Punktdichte: max. 5 % relative Abweichung Kreuz vs. Parallel
distance_tolerance <- 5     # gleicher Abstand: max. 5 m Differenz der mittleren Abstände


for (folder in rds_folders){
  # data frame für statistische Resultate
  stat_df <- data.frame()
  
  # RDS-Files einlesen
  rds_files <- list.files(folder , pattern = "\\.rds$", full.names = TRUE)
  
  # "Methode"
  if(basename(folder) == "01_inside_flightlines"){
      method <- "innerhalb"
    } else {
      method <- "ausserhalb"
    }
  
  for (file_path in rds_files){
    start_time_loop <- now()
    print(paste0("Start mit ", basename(file_path), ": ", start_time_loop))
    
    
    # Zufallsgenerator
    set.seed(100)
    
    # full data
    file <- readRDS(file_path)
    file <- st_drop_geometry(file)
    
    # sample data 
    n_sample <- min(sample_size, nrow(file))  # Entweder sample_size, oder wenn nicht so viele Zellen vorhanden -> Anzahl der Zellen
    
    if (nrow(file) < sample_size){
      print(paste0("ACHTUNG: ", basename(file_path), " hat nur ", nrow(file)," Zellen -> Stichprobe = Grundgesamtheit"))
    }
    
    row_sample <- sample(seq_len(nrow(file)), n_sample)
    file_sample <- file[row_sample,]
    
    # Stratifizierung: Zellen mit vergleichbarer Punktdichte bzw. vergleichbarem Abstand
    file_density  <- dplyr::filter(file, abs(cross_pointdensity - parallel_pointdensity) <= density_tolerance * parallel_pointdensity)
    file_distance <- dplyr::filter(file, abs(distance_cminusp_diff) <= distance_tolerance)
    
    # ---------------------------------------------------
    # t-test
    
    ttest <- t.test(file$penetration_cross, file$penetration_parallel, paired = TRUE, alternative = "two.sided", conf.level = 0.99)
    ttest_sample <- t.test(file_sample$penetration_cross, file_sample$penetration_parallel, paired = TRUE, alternative = "two.sided", conf.level = 0.99)
    
    if (nrow(file_density) >= 2){  # Berechnung nur durchführen, wenn genügend Zellen vorhanden sind, sonst NA
      ttest_equaldensity <- t.test(file_density$penetration_cross, file_density$penetration_parallel, paired = TRUE, alternative = "two.sided", conf.level = 0.99)
      
      ttest_equaldensity_pvalue  <- ttest_equaldensity$p.value
      ttest_equaldensity_meandiff <- ttest_equaldensity$estimate[[1]]
      ttest_equaldensity_confintlow <- ttest_equaldensity$conf.int[1]
      ttest_equaldensity_confinthigh <- ttest_equaldensity$conf.int[2]
    } else{
      ttest_equaldensity_pvalue  <- NA
      ttest_equaldensity_meandiff <- NA
      ttest_equaldensity_confintlow <- NA
      ttest_equaldensity_confinthigh <- NA
    }
    
    if (nrow(file_distance) >= 2){  # Berechnung nur durchführen, wenn genügend Zellen vorhanden sind, sonst NA
      ttest_equaldistance <- t.test(file_distance$penetration_cross, file_distance$penetration_parallel, paired = TRUE, alternative = "two.sided", conf.level = 0.99)
      
      ttest_equaldistance_pvalue <- ttest_equaldistance$p.value
      ttest_equaldistance_meandiff <- ttest_equaldistance$estimate[[1]]
      ttest_equaldistance_confintlow <- ttest_equaldistance$conf.int[1]
      ttest_equaldistance_confinthigh <- ttest_equaldistance$conf.int[2]
    } else{
      ttest_equaldistance_pvalue  <- NA
      ttest_equaldistance_meandiff <- NA
      ttest_equaldistance_confintlow <- NA
      ttest_equaldistance_confinthigh <- NA
    }
    
    ttest_pointdensity <- t.test(file$cross_pointdensity, file$parallel_pointdensity, paired = TRUE, alternative = "two.sided", conf.level = 0.99)
  
    # ---------------------------------------------------
    # Ergebnisse in dataframe schreiben
    stat_df <- rbind(stat_df, data.frame(
      
      # Identifikatoren
      grid = basename(file_path),
      SA_nr = as.integer(strsplit(basename(file_path), "_")[[1]][1]),  # Nummer Untersuchungsgebiet
      method = method,
      
      # Mittlere Penetrationsraten für Parallel- und Kreuzflug
      pr_parallel_mean = mean(file$penetration_parallel, na.rm = TRUE),
      pr_cross_mean    = mean(file$penetration_cross,    na.rm = TRUE),
      
      # t-test für penetrationsraten
      ttest_full_pvalue = ttest$p.value,
      ttest_sample_pvalue = ttest_sample$p.value,
      ttest_pointdensity = ttest_pointdensity$p.value,
      ttest_full_meandiff = ttest$estimate[[1]],  # Mittelwert der Differenz pro Zelle -> Wieviel Prozent mehr/weniger erreicht eine Flugform
      ttest_full_confintlow = ttest$conf.int[1],  # Konfidenzintervall, untere Schwelle
      ttest_full_confinthigh = ttest$conf.int[2],
      ttest_sample_meandiff = ttest_sample$estimate[[1]],
      ttest_sample_confintlow = ttest_sample$conf.int[1],
      ttest_sample_confinthigh = ttest_sample$conf.int[2],
      ttest_pointdensity_meandiff = ttest_pointdensity$estimate[[1]],
      ttest_pointdensity_confintlow = ttest_pointdensity$conf.int[1],
      ttest_pointdensity_confinthigh = ttest_pointdensity$conf.int[2],
      ttest_equaldensity_pvalue  = ttest_equaldensity_pvalue,
      ttest_equaldensity_meandiff = ttest_equaldensity_meandiff,
      ttest_equaldensity_confintlow = ttest_equaldensity_confintlow,
      ttest_equaldensity_confinthigh = ttest_equaldensity_confinthigh,
      ttest_equaldistance_pvalue = ttest_equaldistance_pvalue,
      ttest_equaldistance_meandiff = ttest_equaldistance_meandiff,
      ttest_equaldistance_confintlow = ttest_equaldistance_confintlow,
      ttest_equaldistance_confinthigh = ttest_equaldistance_confinthigh,
      
     
      # Anzahl Zellen in Stichprobe und Grundgesamtheit
      n_full = nrow(file),
      n_sample = n_sample,
      n_equaldensity = nrow(file_density),
      n_equaldistance = nrow(file_distance)
    ))
  }
  
  # Zellgrösse als Zahl aus dem Dateinamen und nach Gebiet und Zellgrösse sortieren
  stat_df$cell_size <- as.numeric(sub(".*_grid_(\\d+)\\.rds$", "\\1", stat_df$grid))
  stat_df <- stat_df[order(stat_df$SA_nr, stat_df$cell_size), ]
  
  # DF speichern pro Ordner
  write.table(stat_df, file.path(save_folder, paste0(method, "_stat_df.csv")), sep = ";", dec = ".", row.names = FALSE, na = "")
  saveRDS(stat_df, file.path(save_folder, paste0(method, "_stat_df.rds")))
  
}

print(paste0("...fertig in ", round(as.numeric(difftime(now(), start_time, units = "mins")), 2), " min"))
