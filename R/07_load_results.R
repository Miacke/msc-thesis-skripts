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

# Ordnerpfade festlegen

inside_calc_stat_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\01_inside_flightlines)"
outside_calc_stat_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\04_calculate_statistics\02_outside_flightlines)"
stat_ana_folder <- r"(A:\11_MasterThesis\01_DefStruktur\07_Auswertungen\05_gebietsmetriken)"

# Ergebnisse laden
ins_stat_df <- readRDS(file.path(stat_ana_folder, "innerhalb_stat_df.rds"))
ots_stat_df <- readRDS(file.path(stat_ana_folder, "ausserhalb_stat_df.rds"))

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
n_df