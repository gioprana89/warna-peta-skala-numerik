

#library(webr)


#library(plyr)
library(readxl)
#library(openxlsx)
#library(data.table)
library(shiny)
#library(shinyAce)
#source("chooser.R")
library(munsell)
#library(lavaan)

#library(mnormt)
#library(curl)
#library(plspm)
library(shinycssloaders)
library(shiny)


library(DT)
library(data.table)

library(leaflet)
library(sf)


########################################
########UI (User Interface)#############
########################################

modul_peta_ui <- function(id) {
  
  
  
  ns <- NS(id)
  
  fluidPage(
  
    
    
    h3("MEMBUAT WARNA PETA BERDASARKAN DATA SKALA NUMERIK",
       style="color:red; text-align:center"),
    
    br(),
    br(),
    br(),
    
    
    fluidRow(
      
      column(4,
             
             radioButtons(ns("warna_peta"), 
                          h4("Warna Peta:",style="color:orange;text-shadow: -1px 0 black,
             0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 
                          c("Greens" = "Greens", "Blues"="Blues", "magma"="magma", "inferno"="inferno"), inline=TRUE, selected = "magma"   ),
             
             
             br()
             
      ),
      
      column(4,
             
             radioButtons(ns("warna_tulisan"), 
                          h4("Warna Tulisan:",style="color:orange;text-shadow: -1px 0 black,
             0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 
                          c("red" = "red", "green"="green", "yellow"="yellow", "blue"="blue"), inline=TRUE, selected = "blue"   ),
             
             
             br()
             
      ),
      
      
      column(4,
             
             sliderInput(ns("ukuran_teks"),  h4("Ukuran Teks:",style="color:orange;text-shadow: -1px 0 black,
                                                                     0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 0,20,3, step = 0.1 ),
             
             
             
             radioButtons(ns("posisi_legend"), 
                          h4("Posisi Kota Legend:",style="color:orange;text-shadow: -1px 0 black,
             0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 
                          c("topright", "bottomright", "bottomleft", "topleft"), inline=TRUE, selected = "topleft"   ),
             
             
             br()
             
      )
      
      
    ), #Akhir fluidrow
    
    
    fluidRow(
      
      column(8,
             
             leafletOutput(ns("mymap"), width = "100%", height = "900px"  ),
             
             
             
             br()
             
      ),
      
      
      column(4,
             
             
             
             fluidRow(
               
               column(8,
                      DT::dataTableOutput(ns("mytable"), width = "100%"),
                      
                      br()
                      
               )
               
               
               
             ), #Akhir fluidrow
             
             
             
             
             
             
             
             br()
             
      )
      
      
    ), #akhir fluidrow
    
    
    
    
    br()
    
  ) #Akhir Fluidpage
  
  
} #Akhir dari modul_peta_ui

#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui











































































########################################
################Server##################
########################################



modul_peta_server <- function(input, output, session) {
  
  
  
  
  
  
  
  
  
  
  
  output$mymap <- renderLeaflet({
    
    
    tambah_marker <- makeIcon(
      iconUrl = c("www/marker2.gif"),
      iconWidth = 20, 
      iconHeight = 20
      
    )
    
    
    
    
    #########Ukuran teks
    
    ukuran_teks <- input$ukuran_teks
    
    ukuran_teks <- paste0(ukuran_teks,"px")
    ukuran_teks <- as.character(ukuran_teks)
    
    
    shp_aceh <- st_read("shp/shp_lengkap_aceh.shp") 
    
    warna = c("orange")
    
    
    qpal <- colorNumeric(input$warna_peta, as.numeric(shp_aceh$Rata.Rata), n = 5)
    
    
    
    keterangan = paste0(shp_aceh$NAME_2,": ", shp_aceh$Rata.Rata)
    
    
    tambah_marker <- makeIcon(
      iconUrl = c("www/marker2.gif"),
      iconWidth = 20, 
      iconHeight = 20
      
    )
    
    
    
    leaflet(shp_aceh) %>%
      addTiles() %>%
      setView(lng = 96.749397, lat = 4.695135, zoom = 7) %>%
      addPolygons(
        color  = ~qpal(as.numeric(Rata.Rata)),
        weight = 1,
        opacity = 1,
        dashArray = 1,
        fillOpacity = 1
        
        
      )%>%  addMarkers( lng = ~longitude, 
                        lat = ~latitude, 
                        label = paste0(keterangan), 
                        icon = tambah_marker,
                        
                        labelOptions = labelOptions(noHide = T, direction = "bottom",
                                                    style = list(
                                                      "color" = input$warna_tulisan,
                                                      "font-family" = "serif",
                                                      "font-style" = "italic",
                                                      "box-shadow" = "0px 0px rgba(0,0,0,0.25)",
                                                      "font-size" = ukuran_teks,
                                                      "background-color" = "rgba(255, 0, 0, 0)",
                                                      "border-color" = "rgba(255, 0, 0, 0)"
                                                    ))) %>%
      addLegend(position = input$posisi_legend, pal = qpal, values = as.numeric(shp_aceh$Rata.Rata),
                title = "Persentase Jumlah Pengusaha<br>Data Simulasi",
                opacity = 1)
    
    
    
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  output$mytable = DT::renderDataTable({
    
    
    shp_aceh <- st_read("shp/shp_lengkap_aceh.shp") 
    
    
    wilayah <- shp_aceh$NAME_2
    
    jumlah <- shp_aceh$Rata.Rat_1
    
    dframe = data.frame(wilayah, jumlah)
    
    colnames(dframe) = c("Wilayah", "Persentase Jumlah Pengusaha (Data Simulasi Saja ya)")
    
    
    print(dframe)
    
  }) 
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
} #akhir dari modul_peta_server

#akhir dari modul_peta_server
#akhir dari modul_peta_server
#akhir dari modul_peta_server

















































































ui <- fluidPage(
  
  
  #includeHTML("intro_home.html"),
  
  
  uiOutput("modul_peta"),
  
  
  br()
  
) #Akhir dari UI











server <- function(input, output) {
  
  
  
  
  
  output$modul_peta <- renderUI({
    
    
    
    #source("module//modul_peta.R")
    callModule(module = modul_peta_server, id = "modul_peta")
    modul_peta_ui(id = "modul_peta")
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
} #Akhir dari server










shinyApp(ui, server)














