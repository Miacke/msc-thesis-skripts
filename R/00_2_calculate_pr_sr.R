# ============================================================
# 00_2_calculate_pr_sr.R
# ============================================================
# Beschreibung:
#
# Input:
#
# Output:
#
#
# Autor:       Mirco Ackermann
# Datum:       02.10.2026
# Projekt:     UNIGIS MasterThesis
#
# Nutzung generativer KI bei der Erstellung dieses Skripts:
#   - Bei der Entwicklung dieses Skripts wurde generative KI (Claude, Anthropic) unterstuetzend eingesetzt
#   - Der Einsatz betraf die Fehlersuche (Debugging) sowie die Klaerung von Funktionialitaet und
#     allfaelliger Besonderheiten einzelner Funktionen
#   - Darueber hinaus wurde die KI als Dialogpartner beim Brainstorming unterstuetzend eingesetzt
#   - Von der KI generierte Vorschlaege, welche mindestens in Ansaetzen in das Skript einflossen,
#     sind allesamt vom Autor geprueft, vollstaendig verstanden und in dessen Verantwortung
# ============================================================

library(lidR)

laz_folder <- r"(A:\11_MasterThesis\01_DefStruktur\02_Data\03_ALS-Data\BEV_Data_02\01_inside_flightlines)"
laz_files <- list.files(laz_folder,pattern = "\\.laz$", full.names = TRUE, recursive = TRUE)
output_path <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\00_02_calculate_pr_sr)"
df <- data.frame()

for (laz_file in laz_files){
  
  print(paste("File: ", laz_file))
  
  # laz-file einlesen, filtern und sortieren
  laz <- readLAS(laz_file)
  laz <- filter_last(laz)  # Pulse = last returns
  laz_sorted <- laz@data[order(gpstime)]  # nach gps-time sortieren
  
  # ---------------------------------------------------------
  # Pulsrate berechnen
  time_diff_pr <- diff(laz_sorted$gpstime)  # Zeitdifferenzen der sortierten Pulse

  median_time_diff_pr <- median(time_diff_pr)  # Median
  pr_median <- 1/median_time_diff_pr  # in Hz
  q_pr <- quantile(time_diff_pr, c(0.25, 0.75))  # Interquantile 25%/75%
  pr_range <- 1/rev(q_pr)  # Bereich zwischen 25%/75%
  
  # ---------------------------------------------------------
  # Scanrate berechnen (ScanDirectionFlag ist bei den Daten nicht befüllt. Man muss die Scanlinien deshalb anhand des Scanangles finden Scanmuster = rotating polygon)
  scanangle_diff <- diff(laz_sorted$ScanAngle)  # zuerst Winkeldifferenzen der sortierten Pulse. Grosse Sprünge = Linienwechsel
  scanangle_diff_signs <- sign(scanangle_diff)  # Da nur kleines Untersuchungsgebiet sind die meisten Winkel abfallend oder ansteigend. jeweils eine Differenz ist gross und zeigt den Scanlinienwechsel
  if (mean(scanangle_diff_signs) > 0){  # bei abfallenden Winkeln zeigt +1 den Scanlinienwechsel bei ansteigenden -1
    scanline_marker <- -1
  } else{
    scanline_marker <- 1
  }
  
  idx <- which(scanangle_diff_signs == scanline_marker) + 1  # der Grosse Sprung an Position x, zeigt dass x+1 zur neuen Linie gehört
  scanline_start <- laz_sorted[idx]
  time_diff_sr <- diff(scanline_start$gpstime)
  
  median_time_diff_sr <- median(time_diff_sr)  # Median
  sr_median <- 1/median_time_diff_sr  # in Hz
  q_sr <- quantile(time_diff_sr, c(0.25, 0.75))  # Interquantile 25%/75%
  sr_range <- 1/rev(q_sr)  # Bereich zwischen 25%/75%
  
  # ---------------------------------------------------------
  # Ergebnisse speichern in df
  
  df <- rbind(df, data.frame(
    laz_filename = basename(laz_file),
    pr_median = pr_median,
    pr_lower     = unname(pr_range[1]),  # pr_range (und die anderen) haben 25% und 75% noch als Namen gespeichert
    pr_upper     = unname(pr_range[2]),
    sr_median    = sr_median,
    sr_lower     = unname(sr_range[1]),
    sr_upper     = unname(sr_range[2])
  ))

}

write.csv(df, file.path(output_path, "pr_sr.csv"), row.names = FALSE)