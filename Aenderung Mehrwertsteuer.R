


haushaltsbudget_filename = "haushaltsbudget.xlsx"
Konsumausgaben_MWST_Klassifikation_selected_filename = "Konsumausgaben_MWST_Klassifikation_selected.RDS"
ausgaben_df_filename = "ausgaben_df.RDS"
hh_typ_filename = "hh_typ.RDS"

mwst_satz_kat <- data.frame(Szenario = c("Aktuell", "Finanzierung Armee (Bundesrat)", "Finanzierung Armee (Ständerat)", "Finanzierung 13. AHV-Rente"),
                            Normal = c(8.1, 8.3, 8.6, 8.5), 
                            Reduziert = 2.6, 
                            Sondersatz = c(3.8, 3.9, 4.1, 4.0), 
                            Nichtsteuerbar = 0, 
                            Ausgenommen = 0)


daten_laden <- function() {



  
  if(!file.exists(Konsumausgaben_MWST_Klassifikation_selected_filename)) {
  
Konsumausgaben_MWST_Klassifikation <- read_excel("Konsumausgaben_MWST_Klassifikation.xlsx")

code_naechstes_level = ""

code_berechnung <- c()

for (level in 2:5) {
  ausgaben_level <- Konsumausgaben_MWST_Klassifikation %>%
    filter(Level == level) %>%
    filter(grepl(code_naechstes_level, Code))
  
  ist_divers = (ausgaben_level$`Besteuerungskategorie (MWSTG)` == "divers")
  
  code_berechnung = c(code_berechnung, ausgaben_level$Code[!ist_divers])
  code_naechstes_level = paste0("^", paste(ausgaben_level$Code[ist_divers], collapse = "|^"))
  
}



Konsumausgaben_MWST_Klassifikation_selected  <<- Konsumausgaben_MWST_Klassifikation %>%
  filter(Code %in% code_berechnung) %>%
  mutate(bezeichnung = paste0(Code, ": ", `Bezeichnung (BFS/HABE)`)) %>%
  rename(code = Besteuerungskategorie_code) %>%
  select(bezeichnung, code) %>%
  mutate(mwst_satz_normal = ifelse(code == "Normal", as.double(mwst_satz_kat[mwst_satz_kat$Szenario == "Aktuell", "Normal"]), 0),
         mwst_satz_reduziert = ifelse(code == "Reduziert", as.double(mwst_satz_kat[mwst_satz_kat$Szenario == "Aktuell", "Reduziert"]), 0),
         mwst_satz_sondersatz = ifelse(code == "Sondersatz", as.double(mwst_satz_kat[mwst_satz_kat$Szenario == "Aktuell", "Sondersatz"]), 0))

saveRDS(Konsumausgaben_MWST_Klassifikation_selected, Konsumausgaben_MWST_Klassifikation_selected_filename)
  } else {
    Konsumausgaben_MWST_Klassifikation_selected <<- readRDS(Konsumausgaben_MWST_Klassifikation_selected_filename)
}

if (!file.exists(haushaltsbudget_filename)) { 
  bfs_download_asset(
    number_bfs = "je-d-20.02.01.02_2022-24",
    destfile = haushaltsbudget_filename
  ) #does not work yet
}

if (any(!file.exists(c(hh_typ_filename, ausgaben_df_filename)))) {
  
sheet_information <- data.frame(name = c("01", "02", "03", "04", "11", "12", "13", "21", "22", "23", "31", "32", "33", "41", "42", "43"), 
                                anzahl_kategorien = c(1, 7, 3, 8, 6, 5, 6, 6, 5, 5, 6, 5, 5, 5, 5, 3))
index_name <- 11
index_einkommen_ausgaben <- index_name - 1
abstand_kategorien <- 3
index_bezeichnung <- 5

ausgaben_df <<- data.frame()
hh_typ <<- data.frame(name = c(), 
                      konsumausgaben = c(), 
                      kategorie = c(),
                      bruttoeinkommen = c(),
                      steuern_total = c(),
                      direkte_bundessteuer = c(),
                      kantonale_steuern = c(),
                      anteil_konsum_Ausgenommen = c(),
                      anteil_konsum_Nichtsteuerbar = c(),
                      anteil_konsum_Normal = c(),
                      anteil_konsum_Reduziert = c(),
                      anteil_konsum_Sondersatz = c())

# # erstes Sheet
# 
# bruttoeinkommen <- as.double(haushaltsbudget$...7[12])
# konsumausgaben <- as.double(haushaltsbudget$...7[16])
# 
# ausgaben <- haushaltsbudget[20:445,] %>%
#   select(...5, ...7) %>%
#   rename(bezeichnung = ...5, wert = ...7) %>%
#   filter(!is.na(bezeichnung)) %>%
#   mutate(wert=ifelse(wert=="( )", 0, wert), wert = as.double(wert)) %>%
#   mutate(anteil = wert/konsumausgaben)
# 
# sum(ausgaben$wert)


for (i in 1:nrow(sheet_information)) {
  haushaltsbudget <- read_excel(haushaltsbudget_filename, sheet = sheet_information$name[i])
  
  
  
  kategorie <- gsub("Detaillierte Haushaltsausgaben nach |Detaillierte Haushaltsausgaben von ", "", haushaltsbudget[2,1])
  kategorie <- gsub("paaren", "paare", kategorie)
  kategorie <- gsub("haushalten", "haushalte", kategorie)
  
  
  for (j in 1:sheet_information$anzahl_kategorien[i]) {

    if (sheet_information$name[i] == "01") {
      kategorie <- "Durchschnittshaushalt"
      name <- "Durchschnittshaushalt"
      
      name_index_einkommen_ausgaben_j <- 7
    } else {
      
      index_name_j <- index_name + abstand_kategorien * (j-1)
      index_einkommen_ausgaben_j <- index_name_j - 1
      name_index_einkommen_ausgaben_j <- paste0("...", index_einkommen_ausgaben_j)
      
      name_0 <- unlist(haushaltsbudget[7, paste0("...", index_name_j)])
      name_1 <- unlist(haushaltsbudget[8, paste0("...", index_name_j)])
      name_2 <- unlist(haushaltsbudget[9, paste0("...", index_name_j)])
      
      if (is.na(name_0)) {
        name_0 <- ""
      } else {
        if (substr(name_0, nchar(name_0), nchar(name_0)) == "-") {
          name_0 <- substr(name_0, 1, nchar(name_0) -1)
        } else {
          name_0 <- paste0(name_0, " ")
        }
      }
      
      if (substr(name_1, nchar(name_1), nchar(name_1)) == "-") {
        name_1 <- substr(name_1, 1, nchar(name_1) -1)
      } else {
        name_1 <- paste0(name_1, " ")
      }
      
      if (is.na(name_2)) {
        name_2 <- ""
      }
        
      name <- paste0(name_0, name_1, name_2)
      
      name <- gsub("\\[1\\]|\\[2\\]|\\[3\\]|\\[4\\]", "", name)
      name <- gsub("  ", " ", name)
    }
    
    konsumausgaben <- haushaltsbudget[16, name_index_einkommen_ausgaben_j]
    
    bruttoeinkommen <- as.double(haushaltsbudget[12, name_index_einkommen_ausgaben_j])
    
    #Steuern
    
    steuern_total <- as.double(haushaltsbudget[455, name_index_einkommen_ausgaben_j])
    direkte_bundessteuer <- as.double(haushaltsbudget[459, name_index_einkommen_ausgaben_j])
    kantonale_steuern <- as.double(haushaltsbudget[460, name_index_einkommen_ausgaben_j])
    
    
    #Detailierte Konsumausgaben
    
    ausgaben <- haushaltsbudget[16:445,] %>%
      rowwise() %>%
      mutate(bezeichnung = paste0(
        c_across(1:5) %>% replace(is.na(.), ""),
        collapse = ""
      )) %>%
      ungroup() %>%
      rename(wert = any_of(name_index_einkommen_ausgaben_j)) %>%
      select(bezeichnung, wert) %>%
      filter(bezeichnung %in% Konsumausgaben_MWST_Klassifikation_selected$bezeichnung) %>%
      mutate(wert=ifelse(wert=="( )", 0, wert), wert = as.double(wert)) 
    
    
    anteile_steuersaetze <- left_join(ausgaben, Konsumausgaben_MWST_Klassifikation_selected, join_by(bezeichnung)) %>%
      group_by(code) %>%
      summarise(wert = sum(wert)) %>%
      ungroup() %>%
      pivot_wider(names_from = code, values_from = wert, names_prefix = "anteil_konsum_")
    
    
    konsumausgaben <- sum(ausgaben$wert)
    
    ausgaben <- ausgaben %>%
      select(wert)
    
    if (ncol(ausgaben_df) == 0) {
      ausgaben_df <<- ausgaben
    } else {
      ausgaben_df <<- cbind(ausgaben_df, ausgaben)
    }
    
    hh_typ <<- rbind(hh_typ, cbind(data.frame(name = name, 
                                        konsumausgaben = konsumausgaben, 
                                        kategorie = kategorie,
                                        bruttoeinkommen = bruttoeinkommen,
                                        steuern_total = steuern_total,
                                        direkte_bundessteuer = direkte_bundessteuer,
                                        kantonale_steuern = kantonale_steuern), anteile_steuersaetze))

  }

}

hh_typ <<- hh_typ %>% 
  mutate(anteil_steuern_total = steuern_total/bruttoeinkommen * 100,
         anteil_dir_bundessteuer = direkte_bundessteuer/bruttoeinkommen * 100,
         anteil_kant_steuern = kantonale_steuern/bruttoeinkommen * 100)
  

saveRDS(ausgaben_df, ausgaben_df_filename)
saveRDS(hh_typ, hh_typ_filename)

} else {
  ausgaben_df <<- readRDS(ausgaben_df_filename)
  
  hh_typ <<- readRDS(hh_typ_filename)
}
  
  ausgaben_alle_HH <<- t(as.matrix(ausgaben_df))

}

aenderung_satz <- function(Normal=mwst_satz_kat[mwst_satz_kat$Szenario == "Aktuell", "Normal"], 
                           Reduziert=mwst_satz_kat[mwst_satz_kat$Szenario == "Aktuell", "Reduziert"], 
                           Sondersatz=mwst_satz_kat[mwst_satz_kat$Szenario == "Aktuell", "Sondersatz"]) {

  aenderung_mwst_satz_kat <- data.frame(Normal = Normal, Reduziert = Reduziert, Sondersatz = Sondersatz, Nichtsteuerbar = 0, Ausgenommen = 0)
  
  Konsumausgaben_MWST_Klassifikation_selected <- Konsumausgaben_MWST_Klassifikation_selected %>%
    mutate(aenderung_mwst_satz_normal = ifelse(code == "Normal", as.double(aenderung_mwst_satz_kat["Normal"]), 0),
           aenderung_mwst_satz_reduziert = ifelse(code == "Reduziert", as.double(aenderung_mwst_satz_kat["Reduziert"]), 0),
           aenderung_mwst_satz_sondersatz = ifelse(code == "Sondersatz", as.double(aenderung_mwst_satz_kat["Sondersatz"]), 0),
           multiplikator_normal = (1+ (aenderung_mwst_satz_normal)/100)/(1 + mwst_satz_normal/100) - 1,
           multiplikator_reduziert = (1+ (aenderung_mwst_satz_reduziert)/100)/(1 + mwst_satz_reduziert/100) - 1,
           multiplikator_sondersatz = (1+ (aenderung_mwst_satz_sondersatz)/100)/(1 + mwst_satz_sondersatz/100) - 1,
           multiplikator_total_mwst_ausgaben_normal = (1-1/(1 + mwst_satz_normal/100)),
           multiplikator_total_mwst_ausgaben_reduziert = (1-1/(1 + mwst_satz_reduziert/100)),
           multiplikator_total_mwst_ausgaben_sondersatz = (1-1/(1 + mwst_satz_sondersatz/100)))
  
  
  aenderungen_vektor <- as.matrix(Konsumausgaben_MWST_Klassifikation_selected[,c("multiplikator_normal", "multiplikator_reduziert", "multiplikator_sondersatz")])
  ausgaben_total_vektor <- as.matrix(Konsumausgaben_MWST_Klassifikation_selected[,c("multiplikator_total_mwst_ausgaben_normal", "multiplikator_total_mwst_ausgaben_reduziert", "multiplikator_total_mwst_ausgaben_sondersatz")])
  
  aenderungen_ausgaben <- as.data.frame(ausgaben_alle_HH %*% aenderungen_vektor)
  names(aenderungen_ausgaben) <- c("aenderungen_ausgaben_normal", "aenderungen_ausgaben_reduziert", "aenderungen_ausgaben_sondersatz")
  ausgaben_total <- as.data.frame(aenderungen_ausgaben + ausgaben_alle_HH %*% ausgaben_total_vektor)
  names(ausgaben_total) <- c("ausgaben_total_normal", "ausgaben_total_reduziert", "ausgaben_total_sondersatz")
  
  
  uebersicht_df <- cbind(hh_typ, aenderungen_ausgaben, ausgaben_total) %>%
                  mutate(aenderungen_ausgaben = aenderungen_ausgaben_normal + aenderungen_ausgaben_reduziert + aenderungen_ausgaben_sondersatz,
                         ausgaben_total = ausgaben_total_normal + ausgaben_total_reduziert + ausgaben_total_sondersatz,
                         aenderungen_ausgaben_12 = aenderungen_ausgaben *12,
                         aenderungen_ausgaben_12_normal = aenderungen_ausgaben_normal *12,
                         aenderungen_ausgaben_12_reduziert = aenderungen_ausgaben_reduziert *12,
                         aenderungen_ausgaben_12_sondersatz = aenderungen_ausgaben_sondersatz *12,
                         ausgaben_total_12 = ausgaben_total *12,
                         ausgaben_total_12_normal = ausgaben_total_normal *12,
                         ausgaben_total_12_reduziert = ausgaben_total_reduziert *12,
                         ausgaben_total_12_sondersatz = ausgaben_total_sondersatz *12,
                         aenderungen_anteil = aenderungen_ausgaben/konsumausgaben * 100,
                         aenderungen_anteil_normal = aenderungen_ausgaben_normal/konsumausgaben * 100,
                         aenderungen_anteil_reduziert = aenderungen_ausgaben_reduziert/konsumausgaben * 100,
                         aenderungen_anteil_sondersatz = aenderungen_ausgaben_sondersatz/konsumausgaben * 100,
                         aenderungen_anteil_einkommen = aenderungen_ausgaben/bruttoeinkommen * 100,
                         aenderungen_anteil_einkommen_normal = aenderungen_ausgaben_normal/bruttoeinkommen * 100,
                         aenderungen_anteil_einkommen_reduziert = aenderungen_ausgaben_reduziert/bruttoeinkommen * 100,
                         aenderungen_anteil_einkommen_sondersatz = aenderungen_ausgaben_sondersatz/bruttoeinkommen * 100,
                         ausgaben_anteil = ausgaben_total/konsumausgaben * 100,
                         ausgaben_anteil_normal = ausgaben_total_normal/konsumausgaben * 100,
                         ausgaben_anteil_reduziert = ausgaben_total_reduziert/konsumausgaben * 100,
                         ausgaben_anteil_sondersatz = ausgaben_total_sondersatz/konsumausgaben * 100,
                         anteil_einkommen_ausgaben_total = ausgaben_total/bruttoeinkommen *100,
                         anteil_einkommen_ausgaben_total_normal = ausgaben_total_normal/bruttoeinkommen *100,
                         anteil_einkommen_ausgaben_total_reduziert = ausgaben_total_reduziert/bruttoeinkommen *100,
                         anteil_einkommen_ausgaben_total_sondersatz = ausgaben_total_sondersatz/bruttoeinkommen *100)
  
  uebersicht_df_steuern_vergleich <- uebersicht_df %>%
    filter(grepl("Einkommensklasse", kategorie)) %>%
    group_by(kategorie) %>%
    mutate(rel_steuern_total = (steuern_total/bruttoeinkommen)/(steuern_total[which.min(bruttoeinkommen)]/min(bruttoeinkommen)) *100,
           rel_bundessteuer = (direkte_bundessteuer/bruttoeinkommen)/(direkte_bundessteuer[which.min(bruttoeinkommen)]/min(bruttoeinkommen)) *100,
           rel_kant_steuern = (kantonale_steuern/bruttoeinkommen)/(kantonale_steuern[which.min(bruttoeinkommen)]/min(bruttoeinkommen)) *100,
           rel_mwst_steuer = (ausgaben_total/bruttoeinkommen)/(ausgaben_total[which.min(bruttoeinkommen)]/min(bruttoeinkommen)) *100,
    ) %>%
    ungroup() %>%
    select(name, kategorie, rel_steuern_total, rel_bundessteuer, rel_kant_steuern, rel_mwst_steuer)
  
  
  uebersicht_df <- left_join(uebersicht_df, uebersicht_df_steuern_vergleich, join_by(name, kategorie))
  
  return(uebersicht_df)
}




