library(shiny)
library(dplyr)
library(stringr)
library(digest)
library(plotly)
library(DT)
library(readxl)
library(udpipe)

# --- CONFIGURACIÓN DE RUTAS Y MODELO IA (NLP) ---
ruta_pentaho <- "C:/saberes_rgpd/datos/clientes_pentaho.csv"
dir_modelos  <- "C:/saberes_rgpd/modelos"
if (!dir.exists(dir_modelos)) dir.create(dir_modelos, recursive = TRUE)

cargar_modelo_nlp <- function() {
  archivos <- list.files(dir_modelos, pattern = "\\.udpipe$", full.names = TRUE)
  if (length(archivos) == 0) {
    dl <- udpipe_download_model(language = "spanish-gsd", model_dir = dir_modelos)
    return(udpipe_load_model(dl$file_model))
  }
  udpipe_load_model(archivos[1])
}

# Patrones de datos sensibles en España
rx_dni   <- "\\b[0-9]{8}[A-Za-z]\\b|\\b[XYZxyz][0-9]{7}[A-Za-z]\\b"
rx_iban  <- "\\bES[0-9]{2}[ -]?[0-9]{4}[ -]?[0-9]{4}[ -]?[0-9]{2}[ -]?[0-9]{10}\\b"
rx_email <- "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}"
rx_tel   <- "\\b[6789][0-9]{8}\\b"

# --- INTERFAZ DE USUARIO (IDENTIDAD SABERES TECH) ---
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background-color: #F4F7F6; font-family: 'Segoe UI', sans-serif; color: #1F2937; }
      .header-bar { background-color: #162B36; color: white; padding: 18px 25px; border-bottom: 4px solid #2A9D8F; margin-bottom: 20px; border-radius: 6px; }
      .header-bar h2 { margin: 0; font-weight: 700; letter-spacing: 0.5px; }
      .brand-dot { color: #E76F51; }
      .brand-accent { color: #2A9D8F; }
      .kpi-card { background: white; padding: 16px; border-radius: 8px; box-shadow: 0 2px 6px rgba(0,0,0,0.06); text-align: center; margin-bottom: 15px; border-top: 4px solid #2A9D8F; }
      .kpi-val { font-size: 26px; font-weight: 700; color: #162B36; }
      .kpi-lbl { font-size: 12px; text-transform: uppercase; color: #6B7280; margin-top: 4px; }
      .semaforo-alto { background: #FEE2E2; color: #991B1B; border: 2px solid #EF4444; padding: 12px; border-radius: 8px; font-weight: 700; text-align: center; margin-bottom: 15px; }
      .semaforo-medio { background: #FEF3C7; color: #92400E; border: 2px solid #F59E0B; padding: 12px; border-radius: 8px; font-weight: 700; text-align: center; margin-bottom: 15px; }
      .semaforo-bajo { background: #D1FAE5; color: #065F46; border: 2px solid #10B981; padding: 12px; border-radius: 8px; font-weight: 700; text-align: center; margin-bottom: 15px; }
      .btn-saberes { background-color: #2A9D8F; color: white; border: none; font-weight: 600; width: 100%; }
      .btn-saberes:hover { background-color: #21867A; color: white; }
    "))
  ),
  
  div(class = "header-bar",
      h2(HTML("SABERES<span class='brand-dot'>&bull;</span><span class='brand-accent'>TECH</span> | Auditor &amp; Sanitizador RGPD Pre-NEXO")),
      tags$small("Nodo Edge 5G (MEC) de protección de datos desde el diseño — Pipeline Pentaho PDI + IA (NLP)")
  ),
  
  sidebarLayout(
    sidebarPanel(
      style = "background: white; border-radius: 8px; box-shadow: 0 2px 6px rgba(0,0,0,0.06);",
      h4("1. Origen de Datos"),
      actionButton("btn_pentaho", "Cargar salida de Pentaho (clientes_pentaho.csv)", class = "btn btn-saberes"),
      hr(),
      fileInput("archivo", "O sube un archivo externo (CSV / Excel):", accept = c(".csv", ".xlsx")),
      h4("2. Motor IA y Seguridad"),
      checkboxInput("usar_nlp", "Activar IA (NLP udpipe) en texto libre", value = TRUE),
      textInput("sal_hash", "Sal criptográfica (SHA-256):", value = "SABERES_NEXO_2026"),
      hr(),
      actionButton("btn_auditar", "Ejecutar Auditoría y Sanitización", class = "btn btn-saberes"),
      br(), br(),
      downloadButton("descargar_limpio", "Descargar CSV Sanitizado para NEXO", style = "width: 100%;")
    ),
    
    mainPanel(
      uiOutput("semaforo_ui"),
      fluidRow(
        column(3, div(class = "kpi-card", div(class = "kpi-val", textOutput("kpi_filas")), div(class = "kpi-lbl", "Registros Analizados"))),
        column(3, div(class = "kpi-card", div(class = "kpi-val", textOutput("kpi_hallazgos")), div(class = "kpi-lbl", "Datos Personales Expuestos"))),
        column(3, div(class = "kpi-card", div(class = "kpi-val", textOutput("kpi_nlp")), div(class = "kpi-lbl", "Entidades IA en Texto Libre"))),
        column(3, div(class = "kpi-card", div(class = "kpi-val", textOutput("kpi_latencia")), div(class = "kpi-lbl", "Latencia Edge (ms/reg)")))
      ),
      tabsetPanel(
        tabPanel("Diagnóstico Visual RGPD",
                 br(),
                 plotlyOutput("grafico_riesgos", height = "340px")
        ),
        tabPanel("Datos Originales (Expuestos)",
                 br(),
                 DTOutput("tabla_original")
        ),
        tabPanel("Datos Sanitizados (Listos para NEXO)",
                 br(),
                 DTOutput("tabla_limpia")
        )
      )
    )
  )
)

# --- LÓGICA DEL SERVIDOR ---
server <- function(input, output, session) {
  datos_entrada <- reactiveVal(NULL)
  resultados    <- reactiveVal(NULL)
  modelo_nlp    <- reactiveVal(NULL)
  
  # Cargar archivo generado por Pentaho
  observeEvent(input$btn_pentaho, {
    req(file.exists(ruta_pentaho))
    df <- read.csv2(ruta_pentaho, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
    datos_entrada(df)
    showNotification(paste("Cargados", nrow(df), "registros desde Pentaho PDI."), type = "message")
  })
  
  # Cargar archivo externo subido por el usuario
  observeEvent(input$archivo, {
    ext <- tools::file_ext(input$archivo$name)
    df <- if (ext == "xlsx") {
      as.data.frame(read_excel(input$archivo$datapath))
    } else {
      tryCatch(
        read.csv2(input$archivo$datapath, fileEncoding = "UTF-8", stringsAsFactors = FALSE),
        error = function(e) read.csv(input$archivo$datapath, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
      )
    }
    datos_entrada(df)
    showNotification(paste("Archivo cargado:", nrow(df), "registros."), type = "message")
  })
  
  # Ejecutar Auditoría + IA + Sanitización
  observeEvent(input$btn_auditar, {
    req(datos_entrada())
    df <- datos_entrada()
    
    withProgress(message = "Ejecutando nodo Edge de sanitización...", value = 0.2, {
      t_inicio <- proc.time()[["elapsed"]]
      
      # 1. Detección estructurada y en texto libre por Regex
      texto_completo <- apply(df, 1, paste, collapse = " ")
      n_dni   <- sum(str_count(texto_completo, rx_dni), na.rm = TRUE)
      n_iban  <- sum(str_count(texto_completo, rx_iban), na.rm = TRUE)
      n_email <- sum(str_count(texto_completo, rx_email), na.rm = TRUE)
      n_tel   <- sum(str_count(texto_completo, rx_tel), na.rm = TRUE)
      
      # 2. Detección IA (NLP) sobre columna de texto libre ("notas" si existe)
      n_entidades_nlp <- 0
      tokens_proteger <- character(0)
      
      if (input$usar_nlp && "notas" %in% names(df)) {
        incProgress(0.3, detail = "Cargando/ejecutando modelo IA (udpipe español)...")
        if (is.null(modelo_nlp())) {
          tryCatch(modelo_nlp(cargar_modelo_nlp()), error = function(e) {
            showNotification("No se pudo descargar el modelo NLP (sin conexión). Continuando con Regex.", type = "warning")
          })
        }
        if (!is.null(modelo_nlp())) {
          anno <- as.data.frame(udpipe_annotate(modelo_nlp(), x = as.character(df$notas)))
          propios <- anno %>% filter(upos == "PROPN", nchar(token) > 2)
          n_entidades_nlp <- nrow(propios)
          tokens_proteger <- unique(propios$token)
        }
      }
      
      # 3. Sanitización (SHA-256 con sal + redacción en texto libre)
      incProgress(0.3, detail = "Aplicando SHA-256 y sanitizando texto libre...")
      sal <- input$sal_hash
      hash_vec <- function(v) vapply(as.character(v), function(x) substr(digest(paste0(sal, x), algo = "sha256"), 1, 16), character(1))
      
      df_limpio <- df
      cols_sensibles <- intersect(c("nombre_contacto", "dni", "email", "telefono", "iban"), names(df_limpio))
      for (col in cols_sensibles) {
        df_limpio[[col]] <- paste0("PSEUDO_", hash_vec(df_limpio[[col]]))
      }
      
      if ("notas" %in% names(df_limpio)) {
        notas_clean <- as.character(df_limpio$notas)
        notas_clean <- str_replace_all(notas_clean, rx_dni,   "[DNI_OCULTO]")
        notas_clean <- str_replace_all(notas_clean, rx_iban,  "[IBAN_OCULTO]")
        notas_clean <- str_replace_all(notas_clean, rx_email, "[EMAIL_OCULTO]")
        notas_clean <- str_replace_all(notas_clean, rx_tel,   "[TEL_OCULTO]")
        if (length(tokens_proteger) > 0) {
          patron_nlp <- paste0("\\b(", paste(str_replace_all(tokens_proteger, "([\\W])", "\\\\\\1"), collapse = "|"), ")\\b")
          notas_clean <- str_replace_all(notas_clean, patron_nlp, "[ENTIDAD_IA_OCULTA]")
        }
        df_limpio$notas <- notas_clean
      }
      
      t_total_ms <- (proc.time()[["elapsed"]] - t_inicio) * 1000
      latencia_reg <- round(t_total_ms / max(nrow(df), 1), 2)
      
      resumen <- data.frame(
        Tipo = c("DNI / NIE", "IBAN Bancario", "Email", "Teléfono", "Entidades IA (Texto Libre)"),
        Hallazgos = c(n_dni, n_iban, n_email, n_tel, n_entidades_nlp)
      )
      
      resultados(list(
        original = df,
        limpio = df_limpio,
        resumen = resumen,
        total_hallazgos = sum(resumen$Hallazgos),
        nlp_hallazgos = n_entidades_nlp,
        latencia_ms = latencia_reg
      ))
    })
  })
  
  # Salidas visuales y KPIs
  output$kpi_filas     <- renderText({ if (is.null(resultados())) "—" else nrow(resultados()$original) })
  output$kpi_hallazgos <- renderText({ if (is.null(resultados())) "—" else resultados()$total_hallazgos })
  output$kpi_nlp       <- renderText({ if (is.null(resultados())) "—" else resultados()$nlp_hallazgos })
  output$kpi_latencia  <- renderText({ if (is.null(resultados())) "—" else paste0(resultados()$latencia_ms, " ms") })
  
  output$semaforo_ui <- renderUI({
    req(resultados())
    tot <- resultados()$total_hallazgos
    if (tot > 200) {
      div(class = "semaforo-alto", paste("RIESGO RGPD ALTO — Se detectaron", tot, "datos personales expuestos. Recomendación: Implantar sanitización automática Pre-NEXO."))
    } else if (tot > 0) {
      div(class = "semaforo-medio", paste("RIESGO RGPD MEDIO — Se detectaron", tot, "exposiciones. Revisión preventiva recomendada."))
    } else {
      div(class = "semaforo-bajo", "RIESGO RGPD BAJO — Archivo apto para carga directa en BI / NEXO.")
    }
  })
  
  output$grafico_riesgos <- renderPlotly({
    req(resultados())
    plot_ly(resultados()$resumen, x = ~Tipo, y = ~Hallazgos, type = "bar",
            marker = list(color = c("#E76F51", "#F4A261", "#2A9D8F", "#264653", "#457B9D"))) %>%
      layout(title = "Distribución de Datos Personales Detectados por Categoría",
             xaxis = list(title = ""), yaxis = list(title = "Incidencias"))
  })
  
  output$tabla_original <- renderDT({
    req(resultados())
    datatable(resultados()$original, options = list(scrollX = TRUE, pageLength = 8))
  })
  
  output$tabla_limpia <- renderDT({
    req(resultados())
    datatable(resultados()$limpio, options = list(scrollX = TRUE, pageLength = 8))
  })
  
  output$descargar_limpio <- downloadHandler(
    filename = function() paste0("saberes_nexo_sanitizado_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content  = function(file) {
      req(resultados())
      write.csv2(resultados()$limpio, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}

shinyApp(ui = ui, server = server)