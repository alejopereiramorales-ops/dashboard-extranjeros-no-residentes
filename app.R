# =======================
# Dashboard Extranjeros — completo (Tablero, Explorar, Estadística, Estimación, Inteligencia, Estacionalidad)
# =======================

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(DT)
library(lubridate)
library(forecast)
library(tidyr)
library(scales)
library(sf)
library(leaflet)
library(stringi)
suppressPackageStartupMessages({
  ok_geodata <- requireNamespace("geodata", quietly = TRUE)
})

# ---------- util ----------
norm_name <- function(x){
  x %>% stringi::stri_trans_general("Latin-ASCII") %>%
    tolower() %>% gsub("[^a-z0-9]+"," ",.) %>% trimws()
}

# ---------- datos ----------
df <- readRDS("data/extranjeros.rds") %>% as_tibble() %>%
  rename(
    anio         = "Año",
    mes          = "Mes",
    departamento = "Departamento",
    ciudad       = "Ciudad",
    pais         = "PaisOEEResidencia",
    cantidad     = "Cant Extranjeros no Residentes"
  )

niv_meses <- c("Ene","Feb","Mar","Abr","May","Jun","Jul","Ago","Sep","Oct","Nov","Dic")
df$mes <- factor(df$mes, levels = niv_meses, ordered = TRUE)
mes_num <- setNames(1:12, niv_meses)
df$fecha <- as.Date(sprintf("%d-%02d-01", df$anio, mes_num[as.character(df$mes)]))

# ---------- mapa (una vez) ----------
load_departamentos_sf <- function(){
  if (file.exists("data/col_departamentos_sf.rds")) return(readRDS("data/col_departamentos_sf.rds"))
  if (ok_geodata) {
    dir.create("data", showWarnings = FALSE)
    shp <- try(geodata::gadm("COL", level = 1, path = "data"), silent = TRUE)
    if (!inherits(shp,"try-error")) { shp <- sf::st_as_sf(shp); saveRDS(shp,"data/col_departamentos_sf.rds"); return(shp) }
  }
  NULL
}
dep_sf <- load_departamentos_sf()
if (!is.null(dep_sf)){
  dep_name_col <- intersect(names(dep_sf), c("NAME_1","NAME_2","NAME_0","NAME_ENG","NAME_LATN"))
  if (length(dep_name_col)==0) dep_name_col <- "NAME_1"
  dep_sf$dep_name_raw  <- dep_sf[[dep_name_col[1]]]
  dep_sf$dep_name_norm <- norm_name(dep_sf$dep_name_raw)
}

# ---------- UI ----------
ui <- dashboardPage(
  dashboardHeader(title = "Extranjeros no residentes en Colombia"),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("Tablero",        tabName = "tablero",        icon = icon("chart-line")),
      menuItem("Explorar",       tabName = "explorar",       icon = icon("table")),
      menuItem("Estadística",    tabName = "estadistica",    icon = icon("calculator")),
      menuItem("Estimación",     tabName = "estimacion",     icon = icon("chart-area")),
      menuItem("Inteligencia",   tabName = "inteligencia",   icon = icon("lightbulb")),
      menuItem("Estacionalidad", tabName = "estacionalidad", icon = icon("calendar-alt"))
    ),
    hr(),
    tags$h5("Filtros"),
    sliderInput("anio","Año:",
                min=min(df$anio,na.rm=TRUE), max=max(df$anio,na.rm=TRUE),
                value=c(min(df$anio,na.rm=TRUE), max(df$anio,na.rm=TRUE)), sep=""
    ),
    selectInput("mes","Mes:", choices = levels(df$mes), multiple = TRUE),
    selectizeInput("departamento","Departamento:", choices = sort(unique(df$departamento)),
                   multiple = TRUE, options = list(plugins=list("remove_button"))),
    selectizeInput("pais","País de residencia:", choices = sort(unique(df$pais)),
                   multiple = TRUE, options = list(plugins=list("remove_button"))),
    actionButton("aplicar","Aplicar filtros", class="btn-primary"),
    actionButton("limpiar","Limpiar filtros")
  ),
  dashboardBody(
    tabItems(
      # ---- TABLERO ----
      tabItem(tabName="tablero",
              fluidRow(
                valueBoxOutput("vb_total",4),
                valueBoxOutput("vb_paises",4),
                valueBoxOutput("vb_top",4)
              ),
              fluidRow(
                box(title="Serie por mes y año", width=6, status="primary", solidHeader=TRUE,
                    plotOutput("plot_serie", height=320)),
                box(title="Top 10 países", width=6, status="primary", solidHeader=TRUE,
                    plotOutput("plot_paises", height=320))
              ),
              fluidRow(
                box(title="Detalle por ciudad", width=12, status="primary", solidHeader=TRUE,
                    DTOutput("tabla_ciudad"))
              )
      ),
      
      # ---- EXPLORAR ----
      tabItem(tabName="explorar",
              box(title="Tabla completa (filtrable)", width=12, status="primary", solidHeader=TRUE,
                  DTOutput("tabla_full"))
      ),
      
      # ---- ESTADÍSTICA ----
      tabItem(tabName="estadistica",
              fluidRow(
                box(title="Configuración", width=12, status="primary", solidHeader=TRUE,
                    selectInput("est_group","Agrupar por:",
                                choices=c("Total (sin agrupar)"="none","Año"="anio",
                                          "Departamento"="departamento","País"="pais","Ciudad"="ciudad"),
                                selected="none"),
                    sliderInput("est_bins","Número de bins (histograma):",5,80,30)
                )
              ),
              fluidRow(
                valueBoxOutput("est_vb_n",4),
                valueBoxOutput("est_vb_sum",4),
                valueBoxOutput("est_vb_mean",4)
              ),
              fluidRow(
                box(title="Histograma de la variable (cantidad)", width=6, status="primary",
                    solidHeader=TRUE, plotOutput("est_hist", height=320)),
                box(title="Boxplot por grupo", width=6, status="primary",
                    solidHeader=TRUE, plotOutput("est_box", height=320))
              ),
              fluidRow(
                box(title="Resumen estadístico por grupo", width=12, status="primary",
                    solidHeader=TRUE, DTOutput("est_table"))
              )
      ),
      
      # ---- ESTIMACIÓN (SARIMA) ----
      tabItem(tabName="estimacion",
              fluidRow(
                box(title="Configuración del modelo", width=12, status="primary", solidHeader=TRUE,
                    checkboxInput("eco_use_filters","Usar filtros actuales (si no, toda la serie)", TRUE),
                    checkboxInput("eco_boxcox","Aplicar Box-Cox (si no, log1p)", TRUE),
                    actionButton("eco_fit","EstimARIMA + Pronosticar 3 años", class="btn-primary"))
              ),
              fluidRow(
                box(title="Histórico + Pronóstico SARIMA (36 meses)", width=8, status="primary",
                    solidHeader=TRUE, plotOutput("eco_plot", height=420)),
                box(title="Resumen del modelo", width=4, status="primary", solidHeader=TRUE,
                    verbatimTextOutput("eco_model"), br(),
                    downloadButton("dl_fc","Descargar pronóstico (CSV)"), br(), br(),
                    DTOutput("eco_fc_table"))
              )
      ),
      
      # ---- INTELIGENCIA ----
      tabItem(tabName="inteligencia",
              fluidRow(
                box(title="Configuración de análisis", width=12, status="primary", solidHeader=TRUE,
                    selectInput("biz_depto","Departamento a analizar:",
                                choices=c("Todos", sort(unique(df$departamento))), selected="Todos"),
                    sliderInput("biz_topN","Top N países:",3,20,10, step=1),
                    selectInput("biz_pais_sel","País a resaltar en el mapa:",
                                choices=c("País líder en cada depto", sort(unique(df$pais))),
                                selected="País líder en cada depto"))
              ),
              fluidRow(
                valueBoxOutput("biz_kpi_pais",6),
                valueBoxOutput("biz_kpi_share",6)
              ),
              fluidRow(
                box(title="Top N países por departamento seleccionado", width=6, status="primary",
                    solidHeader=TRUE, plotOutput("biz_top_barras", height=350)),
                box(title="Tendencia mensual: país líder vs resto", width=6, status="primary",
                    solidHeader=TRUE, plotOutput("biz_trend", height=350))
              ),
              fluidRow(
                box(title="Mapa de participación por departamento", width=12, status="primary",
                    solidHeader=TRUE,
                    if (is.null(dep_sf)) div(style="padding:1rem; color:#a33;",
                                             "⚠️ No se pudo cargar el mapa base (sf). Guarda 'data/col_departamentos_sf.rds'.")
                    else leafletOutput("biz_map", height=520))
              ),
              fluidRow(
                box(title="Resumen ejecutivo (todos los departamentos)", width=12, status="primary",
                    solidHeader=TRUE, downloadButton("biz_dl_tabla","Descargar tabla (CSV)"),
                    br(), br(), DTOutput("biz_tabla_top"))
              ),
              fluidRow(
                box(title="Conclusiones automáticas (listo para copiar)", width=12, status="primary",
                    solidHeader=TRUE, verbatimTextOutput("biz_insights"))
              )
      ),
      
      # ---- ESTACIONALIDAD (robusta) ----
      tabItem(tabName = "estacionalidad",
              fluidRow(
                valueBoxOutput("seas_peak1", width = 3),
                valueBoxOutput("seas_peak2", width = 3),
                valueBoxOutput("seas_low1",  width = 3),
                valueBoxOutput("seas_low2",  width = 3)
              ),
              fluidRow(
                box(title = "Distribución mensual (total en el periodo filtrado)",
                    width = 6, status = "primary", solidHeader = TRUE,
                    plotOutput("seas_bar", height = 340)),
                box(title = "Tabla de meses: total y participación",
                    width = 6, status = "primary", solidHeader = TRUE,
                    DTOutput("seas_table"))
              )
      )
    )
  )
)

# ---------- SERVER ----------
server <- function(input, output, session){
  
  # filtros
  observeEvent(input$limpiar, {
    updateSelectInput(session, "mes", selected = character(0))
    updateSelectInput(session, "departamento", selected = character(0))
    updateSelectInput(session, "pais", selected = character(0))
    updateSliderInput(session, "anio", value = c(min(df$anio,na.rm=TRUE), max(df$anio,na.rm=TRUE)))
  })
  
  dff <- eventReactive(input$aplicar, ignoreInit = TRUE, {
    out <- df %>% filter(anio >= input$anio[1], anio <= input$anio[2])
    if (length(input$mes)) out <- out %>% filter(mes %in% input$mes)
    if (length(input$departamento)) out <- out %>% filter(departamento %in% input$departamento)
    if (length(input$pais)) out <- out %>% filter(pais %in% input$pais)
    out
  })
  df_actual <- reactive({ d <- dff(); if (is.null(d) || nrow(d)==0) df else d })
  
  # ---- tablero KPIs ----
  output$vb_total  <- renderValueBox(valueBox(comma(sum(df_actual()$cantidad,na.rm=TRUE)),
                                              "Total de extranjeros", icon=icon("plane-arrival"), color="orange"))
  output$vb_paises <- renderValueBox(valueBox(n_distinct(df_actual()$pais),
                                              "Países de residencia", icon=icon("globe"), color="blue"))
  output$vb_top    <- renderValueBox({
    top_city <- df_actual() %>% group_by(ciudad) %>%
      summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
      arrange(desc(total)) %>% slice_head(n=1)
    valueBox(if(nrow(top_city)) paste0(top_city$ciudad,": ",comma(top_city$total)) else "—",
             "Ciudad con mayor conteo", icon=icon("city"), color="green")
  })
  
  # ---- tablero plots ----
  output$plot_serie <- renderPlot({
    df_actual() %>% group_by(fecha) %>% summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
      ggplot(aes(fecha,total)) + geom_line() + geom_point() +
      labs(x="Fecha", y="Extranjeros", title="Comportamiento de visitas a Colombia") +
      theme_minimal()
  })
  output$plot_paises <- renderPlot({
    df_actual() %>% group_by(pais) %>% summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
      arrange(desc(total)) %>% slice_head(n=10) %>%
      ggplot(aes(reorder(pais,total), total)) + geom_col() + coord_flip() +
      labs(x=NULL,y="Extranjeros", title="Top 10 países de residencia") + theme_minimal()
  })
  output$tabla_ciudad <- renderDT({
    df_actual() %>% group_by(anio,mes,departamento,ciudad) %>%
      summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
      arrange(desc(total)) %>% datatable(rownames=FALSE, options=list(pageLength=10, scrollX=TRUE))
  })
  output$tabla_full <- renderDT(datatable(df_actual(), rownames=FALSE, filter="top",
                                          options=list(pageLength=15, scrollX=TRUE)))
  
  # ---- estadística ----
  est_data <- reactive({
    d <- df_actual()
    if (input$est_group=="none") d %>% select(anio,mes,departamento,pais,ciudad,cantidad)
    else {
      grp <- rlang::sym(input$est_group)
      d %>% group_by(!!grp) %>% summarise(cantidad=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
        rename(grupo=!!grp)
    }
  })
  output$est_vb_n    <- renderValueBox(valueBox(nrow(est_data()), "Número de observaciones",
                                                icon=icon("hashtag"), color="teal"))
  output$est_vb_sum  <- renderValueBox(valueBox(comma(sum(est_data()$cantidad,na.rm=TRUE)),
                                                "Suma total (cantidad)", icon=icon("plus-circle"), color="yellow"))
  output$est_vb_mean <- renderValueBox(valueBox(round(mean(est_data()$cantidad,na.rm=TRUE),2),
                                                "Promedio", icon=icon("calculator"), color="purple"))
  output$est_hist <- renderPlot({
    d <- est_data(); validate(need(nrow(d)>0,"Sin datos"))
    ggplot(d, aes(cantidad)) + geom_histogram(bins=input$est_bins, boundary=0, closed="left") +
      labs(x="Cantidad", y="Frecuencia",
           title = if(input$est_group=="none") "Histograma (observaciones)"
           else paste0("Histograma (totales por ",input$est_group,")")) +
      theme_minimal()
  })
  output$est_box <- renderPlot({
    d <- est_data(); validate(need(nrow(d)>0,"Sin datos"))
    if (input$est_group=="none") {
      ggplot(d, aes(y=cantidad)) + geom_boxplot(outlier.alpha=.4) +
        labs(x=NULL,y="Cantidad",title="Boxplot (sin agrupar)") + theme_minimal()
    } else {
      d$grupo <- factor(d$grupo,
                        levels = d %>% group_by(grupo) %>% summarise(med=median(cantidad,na.rm=TRUE)) %>%
                          arrange(med) %>% pull(grupo))
      ggplot(d, aes(grupo,cantidad)) + geom_boxplot(outlier.alpha=.4) + coord_flip() +
        labs(x=NULL,y="Cantidad",title=paste0("Boxplot por ",input$est_group)) + theme_minimal()
    }
  })
  output$est_table <- renderDT({
    d <- est_data()
    if (input$est_group=="none")
      out <- d %>% summarise(media=mean(cantidad,na.rm=TRUE), mediana=median(cantidad,na.rm=TRUE),
                             sd=sd(cantidad,na.rm=TRUE), min=min(cantidad,na.rm=TRUE),
                             max=max(cantidad,na.rm=TRUE), n=n())
    else
      out <- d %>% group_by(grupo) %>% summarise(
        media=mean(cantidad,na.rm=TRUE), mediana=median(cantidad,na.rm=TRUE),
        sd=sd(cantidad,na.rm=TRUE), min=min(cantidad,na.rm=TRUE),
        max=max(cantidad,na.rm=TRUE), n=n(), .groups="drop") %>% arrange(desc(media))
    datatable(out, rownames=FALSE, options=list(pageLength=10, scrollX=TRUE))
  })
  
  # ---- estimación (SARIMA) ----
  serie_mensual <- function(datos){
    datos %>% filter(!is.na(fecha)) %>%
      group_by(fecha) %>% summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
      complete(fecha = seq.Date(min(fecha), max(fecha), by="month")) %>%
      arrange(fecha) %>% mutate(total = if_else(is.na(total), NA_real_, total))
  }
  eco_result <- eventReactive(input$eco_fit, {
    d <- if (isTRUE(input$eco_use_filters)) df_actual() else df
    d <- serie_mensual(d)
    y <- ts(d$total, start=c(year(min(d$fecha)), month(min(d$fecha))), frequency=12)
    y <- na.interp(y)
    validate(need(length(y)>=24, "Se requieren al menos 24 meses de datos."))
    validate(need(sd(as.numeric(y))>0, "La serie es demasiado plana para pronosticar."))
    if (isTRUE(input$eco_boxcox)) { lambda <- BoxCox.lambda(y); y_tr <- BoxCox(y,lambda); inv <- function(z) InvBoxCox(z,lambda)
    } else { lambda <- NA_real_; y_tr <- log1p(y); inv <- function(z) expm1(z) }
    fit <- auto.arima(y_tr, seasonal=TRUE, stepwise=FALSE, approximation=FALSE)
    fc_tr <- forecast(fit, h=36)
    fc <- fc_tr; fc$mean <- inv(fc_tr$mean); fc$lower <- apply(fc_tr$lower,2,inv); fc$upper <- apply(fc_tr$upper,2,inv)
    list(fit=fit, fc=fc, fechas=d$fecha, y_hist=as.numeric(y))
  }, ignoreInit=TRUE)
  output$eco_plot <- renderPlot({
    res <- eco_result(); validate(need(!is.null(res),"Haz clic en el botón de estimación"))
    hist_dates <- seq(min(res$fechas), by="month", length.out=length(res$y_hist))
    fut_dates  <- seq(tail(hist_dates,1) %m+% months(1), by="month", length.out=36)
    df_hist <- data.frame(fecha=hist_dates, valor=res$y_hist)
    df_fc   <- data.frame(fecha=fut_dates,  valor=as.numeric(res$fc$mean))
    df_band <- data.frame(fecha=fut_dates, li95=as.numeric(res$fc$lower[,2]), ls95=as.numeric(res$fc$upper[,2]))
    ggplot() +
      geom_ribbon(data=df_band, aes(fecha, ymin=li95, ymax=ls95), alpha=.2) +
      geom_line(data=df_hist, aes(fecha,valor), size=.7) +
      geom_line(data=df_fc,   aes(fecha,valor), size=.8, linetype="dashed") +
      labs(title="Histórico + Pronóstico SARIMA (36 meses)", x="Tiempo", y="Extranjeros no residentes") +
      theme_minimal()
  })
  output$eco_model <- renderPrint({ res <- eco_result(); validate(need(!is.null(res),"")); print(res$fit) })
  output$eco_fc_table <- renderDT({
    res <- eco_result(); validate(need(!is.null(res),""))
    fut_dates <- seq(tail(seq(min(res$fechas), by="month", length.out=length(res$y_hist)),1) %m+% months(1),
                     by="month", length.out=36)
    out <- data.frame(
      Fecha=fut_dates, Pronostico=as.numeric(res$fc$mean),
      LI80=as.numeric(res$fc$lower[,1]), LS80=as.numeric(res$fc$upper[,1]),
      LI95=as.numeric(res$fc$lower[,2]), LS95=as.numeric(res$fc$upper[,2])
    )
    datatable(out, options=list(pageLength=10, scrollX=TRUE), rownames=FALSE)
  })
  output$dl_fc <- downloadHandler(
    filename=function() sprintf("pronostico_%s.csv", Sys.Date()),
    content=function(file){
      res <- eco_result(); req(res)
      fut_dates <- seq(tail(seq(min(res$fechas), by="month", length.out=length(res$y_hist)),1) %m+% months(1),
                       by="month", length.out=36)
      write.csv(data.frame(Fecha=fut_dates, Pronostico=as.numeric(res$fc$mean)),
                file, row.names=FALSE, fileEncoding="UTF-8")
    }
  )
  
  # ---- inteligencia ----
  biz_dep_pais <- reactive({
    df_actual() %>% group_by(departamento,pais) %>%
      summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop")
  })
  biz_tabla_top_react <- reactive({
    d <- biz_dep_pais()
    tot_dep <- d %>% group_by(departamento) %>% summarise(total_dep=sum(total), .groups="drop")
    top_dep <- d %>% group_by(departamento) %>% slice_max(order_by=total, n=1, with_ties=FALSE)
    top_dep %>% left_join(tot_dep, by="departamento") %>%
      transmute(Departamento=departamento, `País TOP`=pais, `Total TOP`=total,
                `Participación TOP (%)`=round(100*total/total_dep,2)) %>%
      arrange(desc(`Total TOP`))
  })
  output$biz_tabla_top <- renderDT(datatable(biz_tabla_top_react(),
                                             options=list(pageLength=10, scrollX=TRUE), rownames=FALSE))
  output$biz_dl_tabla <- downloadHandler(
    filename=function() sprintf("top_pais_por_departamento_%s.csv", Sys.Date()),
    content=function(file){ write.csv(biz_tabla_top_react(), file, row.names=FALSE, fileEncoding="UTF-8") }
  )
  output$biz_kpi_pais <- renderValueBox({
    d <- biz_dep_pais(); if (input$biz_depto!="Todos") d <- d %>% filter(departamento==input$biz_depto)
    validate(need(nrow(d)>0,"Sin datos"))
    top <- d %>% arrange(desc(total)) %>% slice_head(n=1)
    valueBox(if(nrow(top)) top$pais else "—",
             paste0("País que más visita ",
                    if (input$biz_depto=="Todos") "el conjunto seleccionado" else input$biz_depto),
             icon=icon("flag"), color="purple")
  })
  output$biz_kpi_share <- renderValueBox({
    d <- biz_dep_pais(); if (input$biz_depto!="Todos") d <- d %>% filter(departamento==input$biz_depto)
    validate(need(nrow(d)>0,""))
    tot_dep <- sum(d$total,na.rm=TRUE); top <- d %>% arrange(desc(total)) %>% slice_head(n=1)
    share <- if(nrow(top)) round(100*top$total/tot_dep,2) else NA
    valueBox(if(is.na(share)) "—" else paste0(share,"%"),
             "Participación del país líder en el depto seleccionado",
             icon=icon("percentage"), color="maroon")
  })
  output$biz_top_barras <- renderPlot({
    d <- biz_dep_pais(); if (input$biz_depto!="Todos") d <- d %>% filter(departamento==input$biz_depto)
    validate(need(nrow(d)>0,"Sin datos"))
    d %>% group_by(pais) %>% summarise(total=sum(total), .groups="drop") %>%
      arrange(desc(total)) %>% slice_head(n=input$biz_topN) %>%
      ggplot(aes(reorder(pais,total), total)) + geom_col() + coord_flip() +
      labs(x=NULL,y="Extranjeros",
           title=paste0("Top ",input$biz_topN," países — ",
                        if (input$biz_depto=="Todos") "Todos los deptos" else input$biz_depto)) +
      theme_minimal()
  })
  output$biz_trend <- renderPlot({
    d <- df_actual(); if (input$biz_depto!="Todos") d <- d %>% filter(departamento==input$biz_depto)
    validate(need(nrow(d)>0,"Sin datos"))
    top_pais <- d %>% group_by(pais) %>% summarise(tot=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
      arrange(desc(tot)) %>% slice_head(n=1) %>% pull(pais)
    serie <- d %>% mutate(grupo = if_else(pais==top_pais, paste0("Líder: ",top_pais), "Resto")) %>%
      group_by(fecha,grupo) %>% summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop")
    ggplot(serie, aes(fecha,total,color=grupo)) + geom_line(size=.9) +
      labs(x="Fecha", y="Extranjeros",
           title=paste0("Tendencia mensual — ",
                        if (input$biz_depto=="Todos") "Todos los deptos" else input$biz_depto)) +
      theme_minimal()
  })
  biz_map_data <- reactive({
    validate(need(!is.null(dep_sf),"Mapa base no disponible"))
    d <- df_actual()
    tot_dep <- d %>% group_by(departamento) %>% summarise(total_dep=sum(cantidad,na.rm=TRUE), .groups="drop")
    if (input$biz_pais_sel=="País líder en cada depto") {
      top_dep <- d %>% group_by(departamento,pais) %>%
        summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
        group_by(departamento) %>% slice_max(total, n=1, with_ties=FALSE) %>%
        ungroup() %>% left_join(tot_dep, by="departamento") %>%
        mutate(share = if_else(total_dep>0, 100*total/total_dep, NA_real_), label_pais = pais)
    } else {
      sel <- input$biz_pais_sel
      top_dep <- d %>% group_by(departamento,pais) %>%
        summarise(total=sum(cantidad,na.rm=TRUE), .groups="drop") %>%
        right_join(tot_dep, by="departamento") %>% mutate(total=if_else(is.na(total),0,total)) %>%
        group_by(departamento) %>%
        mutate(share = if_else(total_dep>0, 100*if_else(pais==sel,total,0)/total_dep, NA_real_),
               label_pais = sel) %>% filter(pais==sel) %>% ungroup()
    }
    top_dep$dep_name_norm <- norm_name(top_dep$departamento)
    dep_sf %>% left_join(top_dep, by=c("dep_name_norm"="dep_name_norm"))
  })
  output$biz_map <- renderLeaflet({
    shp <- biz_map_data()
    pal <- colorBin("YlOrRd", domain=shp$share,
                    bins=c(0,5,10,20,30,40,50,60,70,80,90,100), na.color="#f0f0f0")
    labels <- sprintf(
      "<strong>%s</strong><br/>País %s: %s<br/>Participación: %s%%<br/>Total depto: %s",
      shp$dep_name_raw,
      if (input$biz_pais_sel=="País líder en cada depto") "líder" else "seleccionado",
      ifelse(is.na(shp$label_pais),"—",shp$label_pais),
      ifelse(is.na(shp$share),"—",round(shp$share,2)),
      ifelse(is.na(shp$total_dep),"—",scales::comma(shp$total_dep))
    ) %>% lapply(htmltools::HTML)
    leaflet(shp, options=leafletOptions(zoomControl=TRUE, minZoom=4)) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(weight=1,color="#555",opacity=1, fillColor=~pal(share), fillOpacity=.85,
                  highlightOptions=highlightOptions(color="#000", weight=2, bringToFront=TRUE),
                  label=labels) %>%
      addLegend("bottomright", pal=pal, values=~share, title="Participación (%)",
                labFormat=labelFormat(suffix="%"), opacity=1)
  })
  
  # ---- estacionalidad (ROBUSTA) ----
  ref_meses <- tibble::tibble(
    mes = factor(niv_meses, levels = niv_meses, ordered = TRUE)
  )
  
  seasonal_df <- reactive({
    d <- df_actual()
    if (is.null(d) || nrow(d)==0) {
      return(ref_meses |> dplyr::mutate(total = 0, share = NA_real_))
    }
    d_sum <- d %>%
      dplyr::group_by(mes) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      dplyr::right_join(ref_meses, by = "mes") %>%
      dplyr::mutate(total = dplyr::if_else(is.na(total), 0, total)) %>%
      dplyr::arrange(mes)
    den <- sum(d_sum$total, na.rm = TRUE)
    d_sum %>% dplyr::mutate(share = ifelse(den > 0, 100 * total / den, NA_real_))
  })
  
  top_bottom_months <- reactive({
    d <- seasonal_df()
    if (sum(d$total, na.rm = TRUE) == 0)
      return(list(top2 = d[1:2,], low2 = d[1:2,]))
    list(
      top2 = d %>% dplyr::arrange(dplyr::desc(total), mes) %>% dplyr::slice_head(n = 2),
      low2 = d %>% dplyr::arrange(total, mes)              %>% dplyr::slice_head(n = 2)
    )
  })
  
  output$seas_peak1 <- renderValueBox({
    t <- top_bottom_months()$top2
    valueBox(if(nrow(t)>=1) as.character(t$mes[1]) else "—",
             paste0("Mes con más visitas (", if(nrow(t)>=1) comma(t$total[1]) else "-", ")"),
             icon=icon("arrow-up"), color="purple")
  })
  output$seas_peak2 <- renderValueBox({
    t <- top_bottom_months()$top2
    valueBox(if(nrow(t)>=2) as.character(t$mes[2]) else "—",
             paste0("2° mes con más visitas (", if(nrow(t)>=2) comma(t$total[2]) else "-", ")"),
             icon=icon("level-up-alt"), color="purple")
  })
  output$seas_low1 <- renderValueBox({
    l <- top_bottom_months()$low2
    valueBox(if(nrow(l)>=1) as.character(l$mes[1]) else "—",
             paste0("Mes con menos visitas (", if(nrow(l)>=1) comma(l$total[1]) else "-", ")"),
             icon=icon("arrow-down"), color="teal")
  })
  output$seas_low2 <- renderValueBox({
    l <- top_bottom_months()$low2
    valueBox(if(nrow(l)>=2) as.character(l$mes[2]) else "—",
             paste0("2° mes con menos visitas (", if(nrow(l)>=2) comma(l$total[2]) else "-", ")"),
             icon=icon("level-down-alt"), color="teal")
  })
  
  output$seas_bar <- renderPlot({
    d <- seasonal_df()
    ggplot(d, aes(mes,total)) + geom_col() +
      labs(x=NULL,y="Extranjeros",
           title="Total por mes (según rango de años y filtros)") +
      theme_minimal()
  })
  output$seas_table <- renderDT({
    d <- seasonal_df() %>%
      dplyr::transmute(Mes=as.character(mes), Total=total,
                       `Participación (%)`=round(share,2))
    datatable(d, rownames=FALSE, options=list(pageLength=12, searching=FALSE))
  })
}

shinyApp(ui, server)












