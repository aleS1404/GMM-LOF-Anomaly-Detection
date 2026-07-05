library(shiny)
library(shinydashboard)
library(plotly)
library(DT)

# ============================================================
# UI
# ============================================================

ui <- dashboardPage(
  
  skin = "blue",
  
  dashboardHeader(
    title = "NSL-KDD Anomaly Detection"
  ),
  
  dashboardSidebar(
    
    sidebarMenu(
      
      menuItem(
        "Dashboard",
        tabName = "dashboard",
        icon = icon("dashboard")
      ),
      
      menuItem(
        "GMM",
        tabName = "gmm",
        icon = icon("chart-area")
      ),
      
      menuItem(
        "LOF",
        tabName = "lof",
        icon = icon("search")
      ),
      
      menuItem(
        "Ensamble",
        tabName = "ensamble",
        icon = icon("project-diagram")
      ),
      
      menuItem(
        "Datos",
        tabName = "datos",
        icon = icon("table")
      )
      
    )
  ),
  
  dashboardBody(
    
    tabItems(
      
      # ============================================================
      # DASHBOARD PRINCIPAL
      # ============================================================
      
      tabItem(
        
        tabName = "dashboard",
        
        fluidRow(
          
          valueBoxOutput("total_obs"),
          valueBoxOutput("anomalias_gmm"),
          valueBoxOutput("anomalias_lof")
          
        ),
        
        fluidRow(
          
          box(
            width = 12,
            title = "Distribución PCA",
            status = "primary",
            solidHeader = TRUE,
            
            plotlyOutput("plot_dashboard")
          )
          
        )
      ),
      
      # ============================================================
      # GMM
      # ============================================================
      
      tabItem(
        
        tabName = "gmm",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Anomalías detectadas con GMM",
            status = "danger",
            solidHeader = TRUE,
            
            plotlyOutput("plot_gmm")
          )
          
        ),
        
        fluidRow(
          
          box(
            width = 12,
            title = "Serie temporal GMM",
            status = "warning",
            solidHeader = TRUE,
            
            plotlyOutput("serie_gmm")
          )
          
        )
        
      ),
      
      # ============================================================
      # LOF
      # ============================================================
      
      tabItem(
        
        tabName = "lof",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Anomalías detectadas con LOF",
            status = "danger",
            solidHeader = TRUE,
            
            plotlyOutput("plot_lof")
          )
          
        ),
        
        fluidRow(
          
          box(
            width = 12,
            title = "Serie temporal LOF",
            status = "warning",
            solidHeader = TRUE,
            
            plotlyOutput("serie_lof")
          )
          
        )
        
      ),
      
      # ============================================================
      # ENSAMBLE
      # ============================================================
      
      tabItem(
        
        tabName = "ensamble",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Anomalías confirmadas por GMM + LOF",
            status = "success",
            solidHeader = TRUE,
            
            plotlyOutput("plot_ensamble")
          )
          
        )
        
      ),
      
      # ============================================================
      # TABLA
      # ============================================================
      
      tabItem(
        
        tabName = "datos",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Tabla de resultados",
            status = "primary",
            solidHeader = TRUE,
            
            DTOutput("tabla")
          )
          
        )
        
      )
      
    )
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output) {
  
  # ============================================================
  # VALUE BOXES
  # ============================================================
  
  output$total_obs <- renderValueBox({
    
    valueBox(
      nrow(df_vis),
      "Total Observaciones",
      icon = icon("database"),
      color = "blue"
    )
    
  })
  
  output$anomalias_gmm <- renderValueBox({
    
    valueBox(
      sum(df_vis$GMM == "Anomalia"),
      "Anomalías GMM",
      icon = icon("exclamation-triangle"),
      color = "red"
    )
    
  })
  
  output$anomalias_lof <- renderValueBox({
    
    valueBox(
      sum(df_vis$LOF == "Anomalia"),
      "Anomalías LOF",
      icon = icon("bug"),
      color = "yellow"
    )
    
  })
  
  # ============================================================
  # DASHBOARD PCA
  # ============================================================
  
  output$plot_dashboard <- renderPlotly({
    
    plot_ly(
      df_vis,
      x = ~PC1,
      y = ~PC2,
      color = ~Real,
      type = "scatter",
      mode = "markers"
    )
    
  })
  
  # ============================================================
  # GMM
  # ============================================================
  
  output$plot_gmm <- renderPlotly({
    
    plot_ly(
      df_vis,
      x = ~PC1,
      y = ~PC2,
      color = ~GMM,
      type = "scatter",
      mode = "markers"
    )
    
  })
  
  output$serie_gmm <- renderPlotly({
    
    plot_ly() %>%
      
      add_markers(
        data = subset(df_serie_gmm, tipo == "Normal"),
        x = ~indice,
        y = ~valor,
        marker = list(
          color = "skyblue",
          size = 3,
          opacity = 0.4
        ),
        name = "Normal",
        text = ~paste(
          "Índice:", indice,
          "<br>Valor:", round(valor, 3),
          "<br>Tipo:", tipo
        )
      ) %>%
      
      add_markers(
        data = subset(df_serie_gmm, tipo == "Anomalia"),
        x = ~indice,
        y = ~valor,
        marker = list(
          color = "red",
          size = 7,
          opacity = 0.9
        ),
        name = "Anomalía",
        text = ~paste(
          "Índice:", indice,
          "<br>Valor:", round(valor, 3),
          "<br>Tipo:", tipo
        )
      ) %>%
      
      layout(
        title = "Serie temporal GMM",
        xaxis = list(title = "Índice"),
        yaxis = list(title = "Valor estandarizado")
      )
  })
  
  # ============================================================
  # LOF
  # ============================================================
  
  output$plot_lof <- renderPlotly({
    
    plot_ly(
      df_vis,
      x = ~PC1,
      y = ~PC2,
      color = ~LOF,
      type = "scatter",
      mode = "markers"
    )
    
  })
  
  output$serie_lof <- renderPlotly({
    
    plot_ly() %>%
      
      add_markers(
        data = subset(df_serie_lof, tipo == "Normal"),
        x = ~indice,
        y = ~valor,
        marker = list(
          color = "skyblue",
          size = 3,
          opacity = 0.4
        ),
        name = "Normal",
        text = ~paste(
          "Índice:", indice,
          "<br>Valor:", round(valor, 3),
          "<br>Tipo:", tipo
        )
      ) %>%
      
      add_markers(
        data = subset(df_serie_lof, tipo == "Anomalia"),
        x = ~indice,
        y = ~valor,
        marker = list(
          color = "red",
          size = 7,
          opacity = 0.9
        ),
        name = "Anomalía",
        text = ~paste(
          "Índice:", indice,
          "<br>Valor:", round(valor, 3),
          "<br>Tipo:", tipo
        )
      ) %>%
      
      layout(
        title = "Serie temporal LOF",
        xaxis = list(title = "Índice"),
        yaxis = list(title = "Valor estandarizado")
      )
  })
  
  # ============================================================
  # ENSAMBLE
  # ============================================================
  
  output$plot_ensamble <- renderPlotly({
    
    plot_ly(
      df_vis,
      x = ~PC1,
      y = ~PC2,
      color = ~Ensamble,
      type = "scatter",
      mode = "markers"
    )
    
  })
  
  # ============================================================
  # TABLA
  # ============================================================
  
  output$tabla <- renderDT({
    
    datatable(df_vis)
    
  })
  
}

# ============================================================
# EJECUTAR APP
# ============================================================

shinyApp(ui, server)