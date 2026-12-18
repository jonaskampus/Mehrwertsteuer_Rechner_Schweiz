
# rm(list = ls())
# options(scipen=999)
# gc(verbose = T)
# 
# #Installing packages and loading them
packages <- c("shiny", "bslib", "BFS", "tidyverse", "readxl", "ggiraph")
# to_install <- packages[!(packages %in% installed.packages()[,"Package"])]
# if(length(to_install) > 0) install.packages(to_install)
for (i in packages){library(i, character.only = TRUE)}
# 
# setwd(dirname(rstudioapi::getSourceEditorContext()$path))

source("Aenderung Mehrwertsteuer.R")

szenario_auswahl <- "Finanzierung Armee (Parlament)"

plot_typ = "standard"

daten_laden()
uebersicht_df <- aenderung_satz(Normal=mwst_satz_kat[mwst_satz_kat$Szenario == szenario_auswahl, "Normal"], 
                                Reduziert=mwst_satz_kat[mwst_satz_kat$Szenario == szenario_auswahl, "Reduziert"], 
                                Sondersatz=mwst_satz_kat[mwst_satz_kat$Szenario == szenario_auswahl, "Sondersatz"])

gg_color_hue <- function(n) {
  hues = seq(15, 375, length = n + 1)
  hcl(h = hues, l = 65, c = 100)[1:n]
}

cols_mwst = gg_color_hue(5)


# Define UI

ui <- page_sidebar(
  tags$head(
    tags$style(HTML("
      /* Sidebar padding */
      .sidebar {
        padding: 10px !important;
      }

      /* Labels */
      .sidebar .control-label {
        font-size: 12px;
        margin-bottom: 2px;
      }

      /* Space between inputs */
      .sidebar .form-group {
        margin-bottom: 8px;
      }

      /* Select inputs */
      .sidebar select.form-control {
        font-size: 12px;
        height: 30px;
        padding: 3px 6px;
      }

      /* Slider labels and values */
      .sidebar .irs {
        font-size: 10px;
      }

      /* Slider vertical spacing */
      .sidebar .form-group:has(.irs) {
        margin-bottom: 4px;
      }

      /* Reduce slider height */
      .sidebar .form-group:has(.irs) {
        margin-bottom: 4px;
      }

      .sidebar .irs {
        font-size: 10px;
      }
      
      #info_btn {
        position: fixed;
        top: 8px;
        right: 16px;
        z-index: 2000;
      }
    "))
  ), title = div("Rechner Mehrwertsteuer Schweiz", 
                 actionButton("info_btn", NULL, icon = icon("circle-info"),
                              class = "btn-sm float-end")),
  
  
  
  
  sidebar = sidebar(width = "350px",
    selectInput(inputId = "szenario",
                                label = "Szenario",
                                choices = c("Eigene Auswahl", mwst_satz_kat$Szenario),
                                selected = szenario_auswahl,
                                selectize = FALSE),
    sliderInput("normalsatz", "Normalsatz (%)", 
                        min = 0, max = 10, value = mwst_satz_kat[mwst_satz_kat$Szenario ==szenario_auswahl, "Normal"], step = 0.1),
  sliderInput("reduziert", "Reduzierter Satz (%)", 
              min = 0, max = 10, value = mwst_satz_kat[mwst_satz_kat$Szenario ==szenario_auswahl, "Reduziert"], step = 0.1),
  sliderInput("sondersatz", "Sondersatz (%)", 
              min = 0, max = 10, value = mwst_satz_kat[mwst_satz_kat$Szenario ==szenario_auswahl, "Sondersatz"], step = 0.1),
  selectInput(inputId = "kategorie",
              label = "Kategorie",
              choices = c(unique(uebersicht_df$kategorie)),
              selected = "Einkommensklasse",
              selectize = FALSE),
  selectInput(inputId = "darstellung",
              label = "Darstellung",
              choices = c("Änderung (in % von Konsumausgaben)", 
                          "Änderung (in % von Bruttoeinkommen)",
                          "Änderung pro Monat (in CHF)", 
                          "Änderung pro Jahr (in CHF)",
                          "Total Mehrwertsteuer (in % von Konsumausgaben)",
                          "Total Mehrwertsteuer (in % von Bruttoeinkommen)",
                          "Total Mehrwertsteuer pro Monat (in CHF)",
                          "Total Mehrwertsteuer pro Jahr (in CHF)",
                          "Verteilung Mwst.-Sätze",
                          "Vergleich Steuern"),
              selected = "Änderung (in % von Konsumausgaben)",
              selectize = FALSE),
  ),
  card(
    girafeOutput('girafe_output')
  )
)

# Define server

server <- function(input, output, session) {
  
  observeEvent(input$info_btn, {
    showModal(modalDialog(
      title = "Information",
      tagList(
        h5("Szenarien"),
        p("Die Szenarien zur Erhöhung der Mehrwertsteuer basieren auf folgenden Quellen (alle Vorschläge wurden abgelehnt):"),
        tags$ul(
          tags$li(strong("Aktuell"), ": ", tags$a(href = "https://www.fedlex.admin.ch/eli/cc/1999/404/de#a130",
                                      "Art. 130 der Bundesverfassung",
                                      target = "_blank",
                                      rel = "noopener noreferrer")),
          tags$li(strong("Finanzierung Armee (Bundesrat)"), ": ", tags$a(href = "https://www.fedlex.admin.ch/eli/fga/2026/2354/de",
                                                             "Botschaft über die Finanzierung von Rüstungsausgaben der Armee durch eine Erhöhung der Mehrwertsteuer und die Schaffung eines Rüstungsfonds (BBl 2026 2354)",
                                                             target = "_blank",
                                                             rel = "noopener noreferrer")),
          tags$li(strong("Finanzierung Armee (Parlament)"), ": ", tags$a(href = "https://www.parlament.ch/centers/eparl/curia/2026/20260051/Schlussabstimmungstext%201%20SN%20D.pdf",
                                                             "Bundesbeschluss über die Finanzierung von Rüstungsausgaben der Armee durch eine Erhöhung der Mehrwertsteuer (Vorschlag Schlussabstimmung)",
                                                             target = "_blank",
                                                             rel = "noopener noreferrer")),
          tags$li(strong("Finanzierung 13. AHV-Rente"), ": ", tags$a(href = "https://www.fedlex.admin.ch/eli/fga/2026/2354/de",
                                                         "Bundesbeschluss über die Zusatzfinanzierung der AHV durch eine Erhöhung der Mehrwertsteuer (BBl 2026 1757)",
                                                         target = "_blank",
                                                         rel = "noopener noreferrer"))
        ),
        h5("Quellen"),
        p("Der Mehrwertsteuerrechner basiert auf",
          tags$a(href = "https://statistik.admin.ch/de/asset/36826354",
               "Daten der Haushaltsbudgeterhebung (HABE) des Bundesamts für Statistik (BFS) der Jahre 2022-2024",
               target = "_blank",
               rel = "noopener noreferrer"),
          "."),
        p("Die Zuordnung der einzelnen Ausgabekategorien basiert auf dem ",
          tags$a(href = "https://www.fedlex.admin.ch/eli/cc/2009/615/de",
                 "Mehrwertsteuergesetz (MWSTG)",
                 target = "_blank",
                 rel = "noopener noreferrer")," und der ", 
            tags$a(href = "https://www.fedlex.admin.ch/eli/cc/2009/828/de",
                   "Mehrwertsteuerverordnung (MWSTV)",
                   target = "_blank",
                   rel = "noopener noreferrer"),". Die Zuordnung erfolgte zuerst durch Anwendung von Claude Sonnet 5.5 und wurde danach noch manuell editiert. Die tatsächliche Besteuerung kann daher von der hier angewendeten Zuordnung abweichen."),
        h5("Code"),
        p("Der Code kann auf ",
          tags$a(href = "https://github.com/jonaskampus/Mehrwertsteuer_Rechner_Schweiz",
                 "Github",
                 target = "_blank",
                 rel = "noopener noreferrer"),
          " eingesehen, kopiert und bearbeitet werden. Texte und Grafiken sind lizenziert unter der ",
  tags$a(href = "https://creativecommons.org/licenses/by-nc-sa/4.0/deed.de",
         "Creative Commons Namensnennung-Nicht kommerziell-Share Alike 4.0 International Lizenz (CC BY-NC-SA 4.0)",
         target = "_blank",
         rel = "noopener noreferrer"),
  "."),
  h5("Kontakt"),
  p("Der Rechner wird von Jonas Kampus betrieben. Feedback und Fehlermeldungen nehme ich gerne ", 
    tags$a(href = "https://github.com/jonaskampus/Mehrwertsteuer_Rechner_Schweiz/issues/new",
          "auf Github",
          target = "_blank",
          rel = "noopener noreferrer")," entgegen.")
      ),
      easyClose = TRUE,   # close by clicking outside or pressing Esc
      footer = modalButton("Close"),
      size = "m"          # "s", "m", "l", or "xl"
    ))
  })
  
  observeEvent(input$szenario, {
    
    if (input$szenario != "Eigene Auswahl") {
      updateSliderInput(
        session,
        "normalsatz",
        value = mwst_satz_kat[mwst_satz_kat$Szenario ==input$szenario, "Normal"]
      )
      
      updateSliderInput(
        session,
        "reduziert",
        value = mwst_satz_kat[mwst_satz_kat$Szenario ==input$szenario, "Reduziert"]
      )
      
      updateSliderInput(
        session,
        "sondersatz",
        value = mwst_satz_kat[mwst_satz_kat$Szenario ==input$szenario, "Sondersatz"]
      )
      }
  }
  )
  
  observeEvent(
    list(input$normalsatz, input$reduziert, input$sondersatz),
    {
      maybe_szenario = mwst_satz_kat$Szenario[mwst_satz_kat$Normal == input$normalsatz &
                                              mwst_satz_kat$Reduziert == input$reduziert &
                                              mwst_satz_kat$Sondersatz == input$sondersatz]
      
      if (length(maybe_szenario) == 0) {
        maybe_szenario <- "Eigene Auswahl"
      } else {
        maybe_szenario <- maybe_szenario[1]
      }
      
      
      updateSelectInput(
        session,
        "szenario",
        selected = maybe_szenario
      )
    },
    ignoreInit = TRUE
  )
  
   observeEvent(input$darstellung, 
              {
    if (input$darstellung == "Vergleich Steuern") {
      alle_kategorien <- unique((uebersicht_df())$kategorie)
      einkommens_kategorien <- alle_kategorien[grepl("Einkommensklasse", alle_kategorien)]

      if (grepl("Einkommensklasse", input$kategorie)) {
        selected_kategorie <- input$kategorie
      } else {
        selected_kategorie <- "Einkommensklasse"
      }

      updateSelectInput(
        session,
        "kategorie",
        choices = einkommens_kategorien,
        selected = selected_kategorie
      )
    } else {
      updateSelectInput(
        session,
        "kategorie",
        choices = c(unique((uebersicht_df())$kategorie)),
        selected = input$kategorie
        )
    }
  })
   
  
  uebersicht_df <- reactive({
    aenderung_satz(
      Normal = input$normalsatz,
      Reduziert = input$reduziert,
      Sondersatz = input$sondersatz
    )
  })
  
  output$girafe_output <- renderGirafe({
  
    
    if (input$darstellung == "Vergleich Steuern") {
      plot_typ = "Vergleich Steuern"
    } else if (input$darstellung == "Verteilung Mwst.-Sätze") {
      plot_typ = "Verteilung Mwst.-Sätze"
    } else {
      plot_typ = "standard"
      
      if (input$darstellung == "Änderung (in % von Konsumausgaben)") {
        input_darstellung = "aenderungen_anteil"
        einheit <- "%"
      } else if (input$darstellung == "Änderung (in % von Bruttoeinkommen)") {
        input_darstellung = "aenderungen_anteil_einkommen"
        einheit <- "%"
      } else if (input$darstellung == "Änderung pro Monat (in CHF)") {
        input_darstellung = "aenderungen_ausgaben"
        einheit <- " CHF"
      } else if (input$darstellung == "Änderung pro Jahr (in CHF)") {
        input_darstellung = "aenderungen_ausgaben_12"
        einheit <- " CHF"
      } else if (input$darstellung == "Total Mehrwertsteuer (in % von Konsumausgaben)") {
        input_darstellung = "ausgaben_anteil"
        einheit <- "%"
      } else if (input$darstellung == "Total Mehrwertsteuer (in % von Bruttoeinkommen)") {
        input_darstellung = "anteil_einkommen_ausgaben_total"
        einheit <- "%"
      } else if (input$darstellung == "Total Mehrwertsteuer pro Monat (in CHF)") {
        input_darstellung = "ausgaben_total"
        einheit <- " CHF"
      } else if (input$darstellung == "Total Mehrwertsteuer pro Jahr (in CHF)") {
        input_darstellung = "ausgaben_total_12"
        einheit <- " CHF"
      }
    }
    
    if (input$kategorie != "Alle Haushaltskategorien") {
      uebersicht_df_selected <- uebersicht_df() %>%
        filter(kategorie == input$kategorie)
    } else {
      uebersicht_df_selected <- uebersicht_df()
    }
    
    uebersicht_df_selected <- uebersicht_df_selected %>% 
      distinct(name, .keep_all = TRUE)
    
    if (grepl("Einkommensklasse", input$kategorie)) {
      uebersicht_df_selected <- uebersicht_df_selected %>%
        mutate(name = sub("(*UCP)^.*?([0-9]+(?:\\s[0-9]+)*(?:\\s*[-\\x{2013}\\x{2014}]\\s*[0-9]+(?:\\s[0-9]+)*)?)$",
                          "\\1", name, perl = TRUE))
    } else if (!grepl("Haushaltstyp", input$kategorie)){
      uebersicht_df_selected <- uebersicht_df_selected %>%
        mutate(name = sub("Paarhaushalte |Paare mit Kindern |Paare mit |Paare |Alleinstehende ", "", name, perl = TRUE),
               name = sub("Kindern", "Kinder", name))
    }
    
    if (plot_typ == "standard") {
      
      
      
      vars_mwst <- paste0(input_darstellung, c("_normal", "_reduziert", "_sondersatz"))
      names_vars_mwst <- c("Normalsatz", "Reduzierter Satz", "Sondersatz")
      cols_vars_mwst <- setNames(cols_mwst[1:3], names_vars_mwst) 

      uebersicht_df_selected <- uebersicht_df_selected %>%
        select(any_of(c("name", vars_mwst, input_darstellung))) %>%
        pivot_longer(any_of(vars_mwst), values_to = "wert", names_to = "satz") %>%
        mutate(name = reorder(name, .data[[input_darstellung]]),
               satz = recode(satz,
                             !!!setNames(
                               names_vars_mwst,
                               vars_mwst
                             )),
               satz = factor(satz, levels = names_vars_mwst)) 
      
      
      
      plot <- uebersicht_df_selected %>%
      ggplot(aes(
        y = name,
        x = wert,
        fill = satz,
        group = satz,
        data_id = satz
      )) +
        geom_col_interactive(position = position_stack(reverse = T), aes(tooltip = sprintf("%.2f%s", wert, einheit))) +
        labs(y = input$kategorie,
             x = input$darstellung) +
        scale_fill_manual(values = cols_vars_mwst, breaks = names_vars_mwst) +
        theme_minimal() +
        theme(legend.position = "top",
              legend.title=element_blank()) +
        theme(axis.line.y = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor.y = element_blank()) +
        geom_text(aes(
                  x = .data[[input_darstellung]],
                  y = name,
                  label = sprintf("%.2f%s", .data[[input_darstellung]], einheit)
                ),
                inherit.aes = T,
                hjust = -0.2,
                size     = calc_element("axis.text.x", theme_get())$size / .pt,
                colour   = calc_element("axis.text.x", theme_get())$colour,
                family   = calc_element("axis.text.x", theme_get())$family,
                fontface = calc_element("axis.text.x", theme_get())$face
              ) +
        coord_cartesian(clip = "off") +
        scale_x_continuous(
          expand = expansion(mult = c(0, 0.25))
        )
      
      
    } else if (plot_typ == "Vergleich Steuern") {
      plot <- uebersicht_df_selected %>%
        select(name, bruttoeinkommen, rel_steuern_total, rel_bundessteuer, rel_kant_steuern, rel_mwst_steuer) %>%
        mutate(name = sub("(*UCP)^.*?([0-9]+(?:\\s[0-9]+)*(?:\\s*[-\\x{2013}\\x{2014}]\\s*[0-9]+(?:\\s[0-9]+)*)?)$",
                          "\\1", name, perl = TRUE)) %>%
      pivot_longer(cols = c(rel_steuern_total, rel_bundessteuer, rel_kant_steuern, rel_mwst_steuer),
                   names_to = "steuerart",
                   values_to = "wert") %>%
      ggplot(aes(
        x = reorder(name, bruttoeinkommen),
        y = wert,
        color = steuerart,
        group = steuerart,
        data_id = steuerart
      )) +
        geom_point_interactive(aes(tooltip = round(wert, 2))) +
        geom_line_interactive() +
        labs(x = input$kategorie,
             y = "Relativer Anteil am Bruttoeinkommen\n(tiefste Einkommensklasse = 100)") +
        scale_color_manual(values = cols_mwst[1:4], labels = c("Direkte Bundessteuer", "Kantonale Einkommens- und Vermögenssteuern", "Mehrwertsteuer (ausgewähltes Szenario)", "Steuern total (ohne Mwst.)")) +
        theme_minimal() +
        theme(legend.position = "top",
              legend.title=element_blank())+
        guides(color = guide_legend(nrow = 2, byrow = TRUE))
    } else if (plot_typ == "Verteilung Mwst.-Sätze") {
      plot <-uebersicht_df_selected %>%
        mutate(name = reorder(name, anteil_konsum_Normal/konsumausgaben)) %>%
        select(name, anteil_konsum_Ausgenommen, anteil_konsum_Nichtsteuerbar, anteil_konsum_Normal, anteil_konsum_Reduziert, anteil_konsum_Sondersatz, konsumausgaben) %>%
        pivot_longer(c(anteil_konsum_Ausgenommen, anteil_konsum_Nichtsteuerbar, anteil_konsum_Normal, anteil_konsum_Reduziert, anteil_konsum_Sondersatz), 
                     names_to = "satz",
                     values_to = "wert") %>%
        mutate(satz = factor(satz, levels = c("anteil_konsum_Normal", 
                                              "anteil_konsum_Reduziert", 
                                              "anteil_konsum_Sondersatz", 
                                              "anteil_konsum_Ausgenommen", 
                                              "anteil_konsum_Nichtsteuerbar"))) %>%
        mutate(satz = recode_factor(satz, "anteil_konsum_Normal" = "Normalsatz",
                                    "anteil_konsum_Reduziert" = "Reduzierter Satz", 
                                    "anteil_konsum_Sondersatz" = "Sondersatz", 
                                    "anteil_konsum_Ausgenommen" = "Ausgenommen", 
                                    "anteil_konsum_Nichtsteuerbar" = "Nicht steuerbar")
        ) %>%
       ggplot(aes(
        y = name,
        x = wert,
        fill = satz,
        data_id = satz,
        group = satz
      )) +
        geom_col_interactive(position = position_fill(reverse = T), aes(tooltip = paste0(round(wert/konsumausgaben * 100,2),"%"))) +
        scale_fill_manual(values = cols_mwst[1:5], labels = c("Normalsatz", "Reduzierter Satz", "Sondersatz", "Ausgenommen", "Nicht steuerbar")) +
        scale_x_continuous(labels = scales::percent) +
        labs(y = input$kategorie,
             x = "Anteil Mehrwertsteuersatz an gesamten Konsumausgaben") +
        theme_minimal() +
        theme(legend.position = "top",
              legend.title=element_blank()) +
        theme(axis.line.y = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor.y = element_blank()) +
        guides(fill = guide_legend(nrow = 2, byrow = TRUE))
    }
    
    girafe(ggobj = plot,
           options = list(
             opts_hover(css = ''),
             #opts_sizing(rescale = TRUE),
             opts_hover_inv(css = "opacity:0.3;"),
             opts_selection(type = "none")))
  })
}

# Create a Shiny app object


shinyApp(ui = ui, server = server)


#Interaktiv
#Andere Farben, evtl. andere Schrift
#Korrekte Zuordnung Steuersätze
#Mit Lohnbeiträgen vergleichen


