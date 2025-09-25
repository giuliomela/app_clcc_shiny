### La mia seconda APP

library(shiny)
library(bslib)
library(tidyverse)
library(here)
library(plotly)
library(readxl)
library(treemapify)
library(colorspace)
library(ggfittext)
library(scales)


table_names <- # nome dei dataset (sono i fogli dell'excel con i dati)
    excel_sheets("data_raw_def.xlsx")

tables <- # tabelle dei dati, lista
    map(
        table_names,
        \(x) read_excel("data_raw_def.xlsx", sheet = x)
    ) |>
    setNames(table_names)



# ripulisco di dati

tables_l <-
    map(
        tables,
        \(x){
            x |>
                filter(Indicatore == "visibile") |> # solo indicatori che vogliamo visualizzare
                group_by(
                    Veicolo, `Impact category`, Unit, Fase2, Methods
                ) |>
                summarise(Valore = sum(Valore), .groups = "drop") |>
                rename(veicolo = Veicolo, categoria = `Impact category`,
                       um = Unit, fase = Fase2, metodo = Methods, valore = Valore) |>
                mutate(veicolo = str_to_sentence(veicolo))
        }
    )

# Manipolo i dati CLCC per ottenere il CLCC non critical

tables_clcc <-
    tables_l %>%
    keep(grepl("clcc", names(.)))

tables_clcc <-
    map(
    tables_clcc,
    \(x){

        x |>
            pivot_wider(names_from = categoria, values_from = valore) |>
            mutate(`non-critical-CLCC` = CLCC - `critical-CLCC`,
                   CLCC = NULL) |>
            pivot_longer(all_of(contains("CLCC")), names_to = "categoria", values_to = "valore")

    }
)

tables_names_matching <-
    intersect(names(tables_l), names(tables_clcc))

tables_l[tables_names_matching] <- tables_clcc[tables_names_matching] # rimpiazzo i nuovi DF CLCC nella lista originaria


tables_tidy <- # lista dei dataset definitiva
    map(
    c("merci", "passeggeri"),
    \(x) {

        out <-
            tables_l %>%
            keep(grepl(x, names(.))) %>%
            bind_rows()

        return(out)
    }
) |> setNames(c("merci", "passeggeri"))



if (isFALSE(identical(sort(unique(tables_tidy$merci$categoria)),
                      sort(unique(tables_tidy$passeggeri$categoria)))))
    stop("Le categorie non sono le stesse nei vari dataset")

if (isFALSE(identical(sort(unique(tables_tidy$merci$fase)),
                      sort(unique(tables_tidy$passeggeri$fase)))))
    stop("Le fasi non sono le stesse nei vari dataset")

# Valori aggregati per categoria (somma delle fasi del ciclo di vita)

tables_tidy_agg <- # dati aggregati
    map(
        tables_tidy,
        \(x){

            x |>
                group_by(veicolo, categoria, metodo, um) |>
                summarise(valore = sum(valore), .groups = "drop")
        }
    )

# definisco le variabili da visualizzare

variabili <-
    list(
        categoria = sort(unique(bind_rows(tables_tidy)[["categoria"]])),
        fase = sort(unique(bind_rows(tables_tidy)[["fase"]])),
        metodo = sort(unique(bind_rows(tables_tidy)[["metodo"]])),
        veicolo_cargo = sort(unique(tables_tidy$merci[["veicolo"]])),
        veicolo_pass = sort(unique(tables_tidy$passeggeri[["veicolo"]]))
    )

source(
    "script_funzioni_server2.R"
)

get_scale_choices <-
    function(um){

        base_choices <- c("Automatica (×10^n)" = "auto", "Valori originali" = "originale")

        if (grepl("kg", um)) {
            return(c(base_choices,
                     "t" = "t", "kg" = "kg", "g" = "g", "mg" = "mg", "μg" = "ug", "ng" = "ng"))
        } else if (grepl("m3", um)) {
            return(c(base_choices,
                     "m³" = "m3", "dm³" = "dm3", "cm³" = "cm3", "mm³" = "mm3"))
        } else if (grepl("MJ", um)) {
            return(c(base_choices,
                     "TJ" = "TJ", "MJ" = "MJ", "kJ" = "kJ", "J" = "J", "mJ" = "mJ"))
        } else {
            return(base_choices)
        }
    }

## Definisco l'aspetto grafico della app

tema <- # tema grafico
    bs_theme(
        version = 5,                            # Use Bootstrap 5
        bootswatch = "minty",                 # Optional: apply a Bootswatch theme
        primary = "#18bc9c",                   # Change primary color (buttons, etc.)
        secondary = "tomato",                 # Optional: secondary color
        base_font = font_google("Nunito")      # Custom font from Google Fonts
        # heading_font = font_google("Montserrat"),
        # code_font = font_google("Fira Code")
    )

ui <-
    fluidPage(
        div(
            class = "bg-primary p-3 mb-4 rounded",
            h2("Studio LCA: mobilità passeggeri e logistica dell'ultimo miglio",
               style = "color: white")
        ),
        theme = tema,
        sidebarLayout(
            sidebarPanel(
                width = 4,
                selectInput(
                    "dataset",
                    "Scegli il dataset (passeggeri vs merci)",
                    choices = c("Passeggeri (passeggero*km)", "Merci (km)")
                ),
                downloadButton("download_data", "Scarica i dati selezionati in formato .csv"), # per scaricare i dati
                selectInput(
                    "palette",
                    "Scegli la tua palette preferita per la visualizzazione",
                    choices = sort(
                        c(
                            "viridis", "magma", "inferno", "plasma", "cividis", "rocket", "mako", "turbo"
                        )
                    ),
                    selected = "viridis"
                )
            ),
            mainPanel( # pannello con 2 righe e due colonne
                fluidRow( # prima riga
                    column(12,
                           tags$h4("Singole categorie d'impatto"),
                           selectInput(
                               "categoria_stacked",
                               label = "Scegli la categoria d'impatto",
                               choices = variabili$categoria
                           ),
                           selectInput(
                               "scala_stacked_ui",
                               label = "Scegli l'unità di misura",
                               choices = NULL
                           ),
                           checkboxInput("checkbox_stacked",
                                         label = "Mostra il totale delle fasi",
                                         value = FALSE),
                           #uiOutput("scala_stacked_ui"),
                           plotlyOutput("plot_stacked")
                    )),
                fluidRow( # seconda riga
                    column(8,
                           tags$h4("Importanza relativa delle diverse fasi del ciclo di vita"),
                           selectInput(
                               "categoria_tree",
                               label = "Scegli la categoria d'impatto",
                               choices = variabili$categoria
                           ),
                           selectInput(
                               "veicolo_tree",
                               label = "Scegli il veicolo di interesse",
                               choices = NULL
                           ),
                           plotOutput("plot_tree")
                    )
                ),
                fluidRow( # terza riga
                    column(12,
                           tags$h4("Confronto tra veicoli per categoria di impatto e fase"),
                           selectInput(
                               "categoria_comparison",
                               label = "Scegli la categoria d'impatto",
                               choices = variabili$categoria
                           ),
                           selectInput( # menù scelta fase
                               "fase_comparison",
                               label = "Scegli la fase di interesse",
                               choices = variabili$fase
                           ),
                           selectInput(
                               "scala_comparison_ui",
                               label = "Scegli l'unità di misura",
                               choices = NULL
                           ),
                           plotlyOutput("plot_comparison")
                    )
                ),
                fluidRow(
                    column(12, # quarta riga
                           tags$h4("Indicatore economico di uso delle risorse CLCC"),
                           checkboxInput("checkbox_clcc_non_c",
                                         label = "CLCC - materiali non critici",
                                         value = TRUE),
                           checkboxInput("checkbox_clcc_c",
                                         label = "CLCC - materiali critici",
                                         value = TRUE),
                           plotlyOutput("plot_clcc")
                    )
                )
            )
        )
    )

# Server

server <-
    \(input, output, session){

        dati_tidy <- # tabella con tutte le osservazioni
            reactive({
                if(input$dataset == "Passeggeri (passeggero*km)") {
                    tables_tidy$passeggeri
                } else if (input$dataset == "Merci (km)") {
                    tables_tidy$merci
                }
            }
            )

        dati_agg <- # tabella con valori aggregati per categoria
            reactive({
                if(input$dataset == "Passeggeri (passeggero*km)") {
                    tables_tidy_agg$passeggeri
                } else if (input$dataset == "Merci (km)") {
                    tables_tidy_agg$merci
                }
            }
            )

        observeEvent(input$dataset, {

            veicoli_disp <- if (input$dataset == "Passeggeri (passeggero*km)"){
                variabili$veicolo_pass
            } else if (input$dataset == "Merci (km)") {
                variabili$veicolo_cargo
            }

            updateSelectInput(
                session,
                inputId = "veicolo_tree",
                choices = veicoli_disp,
                selected = veicoli_disp[1]
            )
        }
        )

        observeEvent(input$categoria_stacked, {

            dati <- dati_tidy()

            um <- dati |>
                filter(categoria == input$categoria_stacked) |>
                pull(um) |>
                unique()

            if (length(um) == 0) um_choices <- "originale"

            um_choices <- get_scale_choices(um = um)

            updateSelectInput(
                session,
                inputId = "scala_stacked_ui",
                choices = um_choices,
                selected = um_choices[1]
            )
        }
        )

        observeEvent(input$categoria_comparison, {

            dati <- dati_tidy()

            um <- dati |>
                filter(categoria == input$categoria_comparison) |>
                pull(um) |>
                unique()

            if (length(um) == 0) um_choices <- "originale"

            um_choices <- get_scale_choices(um = um)

            updateSelectInput(
                session,
                inputId = "scala_comparison_ui",
                choices = um_choices,
                selected = um_choices[1]
            )
        }
        )

        output$plot_stacked <- renderPlotly(
            plot_stacked_vehicle(
                data = dati_tidy(),
                input$categoria_stacked,
                input$palette,
                input$scala_stacked_ui,
                input$checkbox_stacked,
                metodo = "EF" # solo indicatori ambientali
            )
        )
        output$plot_tree <- renderPlot(
            plot_treemap(
                data = dati_tidy(),
                input$categoria_tree,
                input$veicolo_tree,
                input$palette
            )
        )
        output$plot_comparison <- renderPlotly(
            barplot_comparison(
                data = dati_tidy(),
                cat = input$categoria_comparison,
                fas = input$fase_comparison,
                scala = input$scala_comparison_ui,
                palette_type = input$palette
            )
        )

        output$plot_clcc <- renderPlotly(
            barplot_clcc(
                data = dati_tidy(),
                clcc_nc = input$checkbox_clcc_non_c,
                clcc_c = input$checkbox_clcc_c
                )
        )

        # output$plot_comparison_agg <- renderPlotly(
        #     barplot_comparison_wrap(
        #         data = dati_agg(),
        #         cat = input$categoria_comparison_wrap
        #     )
        # )

        output$download_data <- downloadHandler(
            filename = function() {
                paste0("dataset_", tolower(input$dataset), ".csv")
            },
            content = function(file) {
                write_csv(dati_tidy(), file)
            }
        )



    }

shinyApp(
    ui = ui,
    server = server
)

