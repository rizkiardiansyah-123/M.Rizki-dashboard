#==================================================
# DASHBOARD PREDIKSI CURAH HUJAN ARIMA
#==================================================

library(shiny)
library(shinydashboard)
library(forecast)
library(tseries)
library(DT)

#==================================================
# DATA
#==================================================

data_ts <- ts(data_bmkg_2025_2$`curah hujan`)

#==================================================
# MODEL ARIMA
#==================================================

model_arima <- Arima(
  data_ts,
  order = c(3,1,2)
)

#==================================================
# FORECAST
#==================================================

prediksi <- forecast(
  model_arima,
  h = 12,
  level = 95
)

#==================================================
# RESIDUAL
#==================================================

res <- residuals(model_arima)

#==================================================
# UJI NORMALITAS
#==================================================

shapiro_test <- shapiro.test(res)

#==================================================
# UJI LJUNG BOX
#==================================================

ljung_test <- Box.test(
  res,
  lag = 20,
  type = "Ljung-Box"
)

#==================================================
# AKURASI
#==================================================

fit <- fitted(model_arima)

idx <- data_ts != 0

rmse_val <- sqrt(
  mean((data_ts-fit)^2,
       na.rm = TRUE)
)

mae_val <- mean(
  abs(data_ts-fit),
  na.rm = TRUE
)

mape_val <- mean(
  abs(
    (data_ts[idx]-fit[idx])/
      data_ts[idx]
  ),
  na.rm = TRUE
)*100

#==================================================
# TABEL PREDIKSI
#==================================================

tabel_prediksi <- data.frame(
  Periode = 1:12,
  Prediksi = round(as.numeric(prediksi$mean),2),
  Lower95 = round(as.numeric(prediksi$lower[,1]),2),
  Upper95 = round(as.numeric(prediksi$upper[,1]),2)
)

#==================================================
# UI
#==================================================

ui <- dashboardPage(
  
  dashboardHeader(
    title = "Dashboard ARIMA Curah Hujan"
  ),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem(
        "Dashboard",
        tabName = "dashboard",
        icon = icon("chart-line")
      )
    )
  ),
  
  dashboardBody(
    
    fluidRow(
      
      valueBox(
        "ARIMA (3,1,2)",
        "Model Terpilih",
        color = "green",
        width = 3
      ),
      
      valueBox(
        round(AIC(model_arima),2),
        "AIC",
        color = "blue",
        width = 3
      ),
      
      valueBox(
        round(BIC(model_arima),2),
        "BIC",
        color = "orange",
        width = 3
      ),
      
      valueBox(
        round(as.numeric(logLik(model_arima)),2),
        "LogLik",
        color = "red",
        width = 3
      )
      
    ),
    
    fluidRow(
      
      valueBox(
        round(shapiro_test$p.value,4),
        "P-Value Shapiro",
        color = "purple",
        width = 4
      ),
      
      valueBox(
        round(ljung_test$p.value,4),
        "P-Value Ljung Box",
        color = "green",
        width = 4
      ),
      
      valueBox(
        round(mape_val,2),
        "MAPE (%)",
        color = "yellow",
        width = 4
      )
      
    ),
    
    fluidRow(
      
      valueBox(
        round(rmse_val,2),
        "RMSE",
        color = "aqua",
        width = 6
      ),
      
      valueBox(
        round(mae_val,2),
        "MAE",
        color = "maroon",
        width = 6
      )
      
    ),
    
    fluidRow(
      
      box(
        title = "Grafik Prediksi Curah Hujan",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        
        plotOutput("forecastPlot")
      )
      
    ),
    
    fluidRow(
      
      box(
        title = "Tabel Prediksi",
        width = 12,
        status = "success",
        solidHeader = TRUE,
        
        DTOutput("tabelPrediksi")
      )
      
    ),
    
    fluidRow(
      
      box(
        title = "Plot Residual",
        width = 6,
        status = "warning",
        solidHeader = TRUE,
        
        plotOutput("residualPlot")
      ),
      
      box(
        title = "Normal QQ Plot",
        width = 6,
        status = "danger",
        solidHeader = TRUE,
        
        plotOutput("qqPlot")
      )
      
    ),
    
    fluidRow(
      
      box(
        title = "ACF Residual",
        width = 6,
        status = "warning",
        solidHeader = TRUE,
        
        plotOutput("acfPlot")
      ),
      
      box(
        title = "PACF Residual",
        width = 6,
        status = "danger",
        solidHeader = TRUE,
        
        plotOutput("pacfPlot")
      )
      
    ),
    
    fluidRow(
      
      box(
        title = "Kesimpulan Diagnostik",
        width = 12,
        status = "info",
        solidHeader = TRUE,
        
        h4(
          paste(
            "P-value Shapiro =",
            round(shapiro_test$p.value,4)
          )
        ),
        
        h4(
          paste(
            "P-value Ljung Box =",
            round(ljung_test$p.value,4)
          )
        ),
        
        p(
          "Jika p-value Shapiro > 0,05 maka residual berdistribusi normal."
        ),
        
        p(
          "Jika p-value Ljung-Box > 0,05 maka residual bersifat white noise dan model layak digunakan untuk peramalan."
        )
        
      )
      
    )
    
  )
  
)

#==================================================
# SERVER
#==================================================

server <- function(input, output){
  
  output$forecastPlot <- renderPlot({
    
    plot(
      prediksi,
      main = "Prediksi Curah Hujan 12 Periode Ke Depan",
      xlab = "Periode",
      ylab = "Curah Hujan"
    )
    
  })
  
  output$tabelPrediksi <- renderDT({
    
    datatable(
      tabel_prediksi,
      rownames = FALSE,
      options = list(
        pageLength = 12
      )
    )
    
  })
  
  output$residualPlot <- renderPlot({
    
    plot(
      res,
      type = "l",
      main = "Residual Model ARIMA",
      ylab = "Residual"
    )
    
    abline(
      h = 0,
      col = "red"
    )
    
  })
  
  output$qqPlot <- renderPlot({
    
    qqnorm(res)
    qqline(res,col="red")
    
  })
  
  output$acfPlot <- renderPlot({
    
    acf(
      res,
      main = "ACF Residual"
    )
    
  })
  
  output$pacfPlot <- renderPlot({
    
    pacf(
      res,
      main = "PACF Residual"
    )
    
  })
  
}

#==================================================
# JALANKAN DASHBOARD
#==================================================

shinyApp(
  ui = ui,
  server = server
)