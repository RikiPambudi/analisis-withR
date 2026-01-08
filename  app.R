library(shiny)
library(dplyr)
library(ggplot2)

# ======================================
# DATA PENJUALAN MEGA RITELINDO
# ======================================
sales_data <- data.frame(
  Tanggal = as.Date(c(
    "2025-10-01","2025-10-15","2025-10-30",
    "2025-11-05","2025-11-20","2025-11-25",
    "2025-12-01","2025-12-10","2025-12-25","2025-12-30"
  )),
  Lokasi = c(
    "Jakarta","Surabaya","Bandung",
    "Jakarta","Surabaya","Bandung",
    "Jakarta","Surabaya","Bandung","Jakarta"
  ),
  Kategori = c(
    "Elektronik","Pakaian","Makanan",
    "Pakaian","Elektronik","Pakaian",
    "Makanan","Makanan","Elektronik","Elektronik"
  ),
  Total_Penjualan = c(500,120,80,200,350,150,100,90,450,600),
  Margin = c(15,25,35,22,18,28,30,33,17,14)
)

# ======================================
# UI
# ======================================
ui <- fluidPage(
  
  titlePanel("Dashboard Penjualan Mega Ritelindo - Q4 2025"),
  
  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput(
        inputId = "lokasi",
        label = "Pilih Lokasi:",
        choices = unique(sales_data$Lokasi),
        selected = unique(sales_data$Lokasi)
      ),
      
      radioButtons(
        inputId = "metrik",
        label = "Pilih Metrik:",
        choices = c(
          "Total Penjualan" = "penjualan",
          "Margin Keuntungan" = "margin"
        ),
        selected = "penjualan"
      )
    ),
    
    mainPanel(
      plotOutput("barPlot", height = "450px")
    )
  )
)

# ======================================
# SERVER
# ======================================
server <- function(input, output) {
  
  data_filtered <- reactive({
    sales_data %>%
      filter(Lokasi %in% input$lokasi)
  })
  
  data_agregat <- reactive({
    if (input$metrik == "penjualan") {
      data_filtered() %>%
        group_by(Kategori, Lokasi) %>%
        summarise(Nilai = sum(Total_Penjualan), .groups = "drop")
    } else {
      data_filtered() %>%
        group_by(Kategori, Lokasi) %>%
        summarise(Nilai = mean(Margin), .groups = "drop")
    }
  })
  
  output$barPlot <- renderPlot({
    ggplot(data_agregat(),
           aes(x = Kategori, y = Nilai, fill = Lokasi)) +
      geom_bar(stat = "identity", position = position_dodge()) +
      labs(
        title = ifelse(
          input$metrik == "penjualan",
          "Perbandingan Total Penjualan per Kategori",
          "Perbandingan Margin Keuntungan per Kategori"
        ),
        x = "Kategori Produk",
        y = ifelse(
          input$metrik == "penjualan",
          "Total Penjualan (Rp Juta)",
          "Margin Keuntungan (%)"
        ),
        fill = "Lokasi"
      ) +
      theme_minimal()
  })
}

# ======================================
# RUN APP
# ======================================
shinyApp(ui = ui, server = server)
