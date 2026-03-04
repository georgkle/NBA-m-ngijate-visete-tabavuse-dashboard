library(shiny)
library(dplyr)
library(ggplot2)
library(grid)
library(jpeg)


kolm_suurust <- function(andmed, suurus1, suurus2, suurus3, piir1, piir2){
  andmed %>%
    mutate(uus_suurus = ifelse(viskeid <= piir1, suurus1,
                               ifelse(viskeid <= piir2, suurus2, suurus3)))
}

kuusnurk <- function(x, y, pindala){
  r <- sqrt(2 * sqrt(3) / 9 * pindala)
  x_coord <- x + c(0, sqrt(3)/2*r, sqrt(3)/2*r, 0, -sqrt(3)/2*r, -sqrt(3)/2*r)
  y_coord <- y + c(r, r/2, -r/2, -r, -r/2, r/2)
  data.frame(x_kuusnurk = x_coord, y_kuusnurk = y_coord)
}
#teeme kuusnurkade funktsiooni
tee_kuusnurgad <- function(valitud_mangija_agr){
  valitud_mangija_agr_kuusnurgad <- data.frame()
  
  for (i in 1:nrow(valitud_mangija_agr)) {
    x_uus  <- valitud_mangija_agr[i,]$x_uus
    y_uus  <- valitud_mangija_agr[i,]$y_uus
    suurus <- valitud_mangija_agr[i,]$uus_suurus
    
    andmed_i <- kuusnurk(x_uus, y_uus, suurus * 40)
    andmed_i$grupp   <- paste(x_uus, y_uus)
    andmed_i$viskeid  <- rep(valitud_mangija_agr[i,]$viskeid, 6)
    andmed_i$tabavus  <- rep(valitud_mangija_agr[i,]$tabavus, 6)
    
    valitud_mangija_agr_kuusnurgad <- rbind(valitud_mangija_agr_kuusnurgad, andmed_i)
  }
  
  valitud_mangija_agr_kuusnurgad
}

setwd("your working directory path")

nba <- read.csv("NBA_20_21.csv")

manguvaljak <- rasterGrob(
  readJPEG("nba_court.jpg"),
  width = unit(1, "npc"),
  height = unit(1, "npc")
)

ui <- fluidPage(
  titlePanel("NBA hooaeg 20/21"),
  sidebarLayout(
    sidebarPanel(
      selectInput("meeskond", "Vali meeskond", choices = sort(unique(nba$TEAM_NAME))),
      selectInput("mangija", "Vali mängija", choices = "")
    ),
    mainPanel(
      plotOutput("viskeprofiil", height = "650px")
    )
  )
)


server <- function(input, output, session){
  
  observe({
    req(input$meeskond)
    players <- nba %>%
      filter(TEAM_NAME == input$meeskond) %>%
      distinct(PLAYER_NAME) %>%
      arrange(PLAYER_NAME) %>%
      pull(PLAYER_NAME)
    
    updateSelectizeInput(
      session = session,
      inputId = "mangija",
      choices = players,
      selected = players[1],
      server = TRUE
    )
  })
  
  output$viskeprofiil <- renderPlot({
    req(input$meeskond, input$mangija)
    
    valitud <- nba %>%
      filter(TEAM_NAME == input$meeskond, PLAYER_NAME == input$mangija)
    
    req(nrow(valitud) > 0)
    valitud_mangija_agr <- valitud %>%
      mutate(
        x_uus = round(LOC_X, -1),
        y_uus = round(LOC_Y, -1)
      ) %>%
      group_by(PLAYER_NAME, TEAM_NAME, x_uus, y_uus) %>%
      summarise(
        viskeid = n(),
        tabavus = sum(SHOT_MADE_FLAG) / n() * 100,
        .groups = "drop"
      )
    
    # 3) määra kuusnurkade suurus (vali siia enda piirid/suurused)
    # Kui sul olid kodutöös konkreetsed väärtused, pane needsamad.
    valitud_mangija_agr <- kolm_suurust(
      valitud_mangija_agr,
      suurus1 = 1, suurus2 = 3, suurus3 = 5,
      piir1 = 10, piir2 = 20
    )
    
    valitud_mangija_agr_kuusnurgad <- tee_kuusnurgad(valitud_mangija_agr)
    
    ggplot(valitud_mangija_agr_kuusnurgad,
           aes(x = x_kuusnurk, y = y_kuusnurk,
               group = grupp, colour = tabavus, fill = tabavus)) +
      annotation_custom(manguvaljak, -250, 250, -50, 420) +
      geom_polygon() +
      coord_cartesian(xlim = c(-250, 250), ylim = c(-50, 300)) +
      theme_void() +
      scale_color_gradient2(
        low = "#ABCDBC", mid = "#EFF471", high = "#D9060B",
        midpoint = 50
      ) +
      scale_fill_gradient2(
        low = "#ABCDBC", mid = "#EFF471", high = "#D9060B",
        midpoint = 50
      ) +
      theme(legend.position = "bottom")
    
  }, res = 110)
}

shinyApp(ui = ui, server = server)