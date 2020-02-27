library(shiny)
library(shinythemes)
library(tidyverse)
library(ggthemes)
library(ggmap)
library(plotly)
library(circlize)
library(DT)
library(colorspace)
library(reshape2)
library(highcharter)

myColors <- c("#E570F0","#1EB1F3","#1DBE7F","#C2D6ED",
              "#009E73","#0072B2","#CC79A7","#999999","#E69F00")

mycolors <- c(rainbow_hcl(5, start = 270, end = 150),
              rainbow_hcl(5, start = 90, end = -30))



f1 <- read_csv("www/formule1.csv")

annees_historiques <- c(2016, 2012, 2008, 1989, 1987, 1984, 
                        1976, 1970, 1965, 1964, 1957)

annees <- f1$year

circuit_year <- f1 %>%
  distinct(year) %>%
  arrange(desc(year))


#---------------- Utilisateur ---------------#
ui <- fluidPage(theme = shinytheme("flatly"),
                tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
                navbarPage(title = "Formule 1",
                           position = "static-top", responsive = T,
                           #----------- Accueil -----------#
                           tabPanel("Accueil", class="accueil", 
                                    imageOutput("ferrari.png", 
                                                width = "100%", 
                                                height = "100vh")),
                           #----------- Pilotes -----------#
                           tabPanel("Pilotes", class="pages",
                                   tabsetPanel(
                                     tabPanel("Victoire",
                                              fluidRow(
                                                sidebarLayout(
                                                  sidebarPanel(
                                                    sliderInput("nb_victoire",
                                                                label = "Nombre de victoire:",
                                                                5, 70, value = 20)),
                                                  mainPanel(plotlyOutput("barplot_vict")))),
                                              fluidRow(
                                                column(4, DTOutput("pWins")),
                                                column(8, plotlyOutput("vic_annee"))),
                                              fluidRow(
                                                column(4, DTOutput("pole")),
                                                column(8, plotOutput("polar_pole"))),
                                              fluidRow(
                                                column(4, DTOutput("champ")),
                                                column(8, plotlyOutput("nb_champ")))
                                              ),
                                     tabPanel("Années historiques",
                                              fluidRow(
                                                sidebarLayout(
                                                  sidebarPanel(
                                                    selectInput("annee_hist", "Année:", 
                                                                choices = annees_historiques)),
                                                  mainPanel(plotlyOutput("plot_top2")
                                                  ))
                                              ),
                                              fluidRow(
                                                column(4,
                                                       DTOutput(outputId = "comapar")),
                                                column(8,
                                                  plotOutput("bar_comp"))
                                              )),
                                     tabPanel("Nationalité",
                                              fluidRow(
                                                sidebarLayout(
                                                  sidebarPanel(
                                                    sliderInput("nb_nationality",
                                                                label = "Nombre de nationalité:",
                                                                1, 120, value = 10)),
                                                  mainPanel(plotlyOutput("barplot_nation")))
                                              ))
                                     
                                   )),
                           #----------- Constructeurs -----------#
                           tabPanel("Constructeurs", class="pages",
                                    tabsetPanel(
                                      tabPanel("Victoire",
                                               sidebarLayout(
                                                 sidebarPanel(
                                                   sliderInput("nb_vict_cons",
                                                               label = "Nombre de victoire:",
                                                               1, 100, value = 25)),
                                                 mainPanel(class= "plot-cons",plotlyOutput("barplot_cons")
                                                 ))
                                               ),
                                      tabPanel("Pilotes engagés",
                                               sidebarLayout(
                                                 sidebarPanel(
                                                   sliderInput("lpc",
                                                               label = "Meilleur Pilote par Ecurie:",
                                                               1, 100, value = 25)),
                                                 mainPanel(class= "plot-circ",plotOutput("circo_plot")
                                                 )))
                                    )),
                           #----------- Analyses -----------#
                           tabPanel("Analyses",  class="pages",
                                    fluidRow(
                                      column(6, fluidRow(
                                        column(2,
                                               selectInput("circ_year", "Année:",
                                                           choices = circuit_year))
                                      ),
                                      highchartOutput("carte")),
                                      column(6, DTOutput(outputId = "c_year"))),
                                    fluidRow(
                                      column(6, verbatimTextOutput(outputId = "summary")),
                                      column(6, DTOutput(outputId = "all_circuit")))
                                    ),
                           #----------- Data -----------#
                           tabPanel("Data",  class="pages",
                                    DTOutput(outputId = "formule1"))
                           )
   
)

#---------------- Server --------------------#
options(shiny.deprecation.messages=FALSE)
server <- function(input, output) {
  
  #--------------- Pilotes -----------------#
  
  #-- Victoire par pilot --#
  output$barplot_vict <- renderPlotly({
    vp <- f1 %>% 
      filter(positionOrder==1) %>% 
      group_by(pilot, circuitRef) %>% 
      summarise(count=n()) %>%
      mutate(nbWinsPilot=sum(count)) %>%
      filter(nbWinsPilot>input$nb_victoire) %>%
      ggplot(aes(x=reorder(pilot, nbWinsPilot),y= count)) +
      geom_bar(aes(fill=circuitRef),stat='identity')+
      coord_flip()+
      scale_fill_viridis_d(option = "C")+
      theme_fivethirtyeight()+
      theme(legend.position = "none")+
      labs(title="Victoire par pilote",
           y="Nombre de victoire", x="Pilote")
    
    ggplotly(vp)
  })
  
  #-- Victoire par Saison --#
  output$pWins <- renderDT({
    vict_a <- f1 %>% 
      filter(positionOrder==1) %>% 
      group_by(pilot) %>% 
      summarise(nbWinsPilot=n()) %>%
      filter(nbWinsPilot>10)
    
    DT::datatable(vict_a, options = list(searching=FALSE))
  })
  
  output$vic_annee <- renderPlotly({
    va <- f1 %>% 
      filter(positionOrder==1) %>% 
      group_by(pilot, year) %>% 
      summarise(nb=n()) %>%
      mutate(nbwin=sum(nb)) %>%
      filter(nbwin>=20) %>% 
      arrange(year) %>%
      ggplot(aes(x = factor(year), y = nb))+
      geom_histogram(aes(year,fill=pilot),col="black",
                     size=.2,stat = "identity")+
      theme_fivethirtyeight()+
      labs(title="Victoire Par Saison", 
           subtitle="Des pilotes ayant eu au moins \n20 victoires dans leur carrière",
           x = "Année", y = "Nombre Victoire")+
      scale_x_continuous(breaks = seq(1945, 2020, 5),
                         limits=c(1945, 2020))+
      scale_fill_manual(values = c(myColors, mycolors))
    va <- ggplotly(va)
  })

  
  #-- Pole Position --#
  output$pole <- renderDT({
    pole_po <- f1 %>%
      filter(grid==1) %>%
      group_by(pilot, circuitRef) %>%
      summarise(count=n()) %>%
      mutate(Pole=sum(count)) %>%
      arrange(desc(Pole)) %>%
      filter(Pole>=20) %>%
      distinct(pilot, Pole)
    DT::datatable(pole_po, options = list(searching=FALSE))
  })
  
  output$polar_pole <- renderPlot({
    pole_p <- f1 %>%
      filter(grid==1) %>%
      group_by(pilot, circuitRef) %>%
      summarise(count=n()) %>%
      mutate(Pole=sum(count)) %>%
      arrange(desc(Pole)) %>%
      filter(Pole>=20)
    
    ggplot(pole_p, aes(x=reorder(pilot, Pole), y=count))+
      geom_bar(aes(fill=circuitRef), stat="identity")+
      theme_minimal()+
      theme(legend.position = "none") +
      labs(title="Nombre de Pole Position", 
           x="Pilot", y="Pole Position")+
      scale_fill_viridis_d()+
      coord_polar()
  })
  
  
  #-- Champion du monde --#
  output$champ <- renderDT({
    ch <- f1 %>%
      group_by(pilot, year) %>%
      mutate(Nombre_Point= cumsum(points)) %>%
      arrange(desc(Nombre_Point))  %>%
      select(pilot, year) %>%
      distinct(pilot, .keep_all = T) %>%
      group_by(year) %>%
      slice(1) %>%
      group_by(pilot) %>%
      add_count(pilot, sort = T) %>%
      rename(Nb_Champion=n)
    DT::datatable(ch, options = list(searching=FALSE))
  })
  
  output$nb_champ <- renderPlotly({
    p <- f1 %>%
      group_by(pilot, year) %>%
      mutate(Nombre_Point= cumsum(points)) %>%
      arrange(desc(Nombre_Point))  %>%
      select(pilot, year, Nombre_Point) %>%
      distinct(pilot, .keep_all = T) %>%
      group_by(year) %>%
      slice(1) %>%
      group_by(pilot) %>%
      add_count(pilot, sort = T) %>%
      rename(Nb_Champion=n) %>%
      distinct(pilot, .keep_all = T) %>%
      ggplot(aes(x=reorder(pilot, Nb_Champion), y=Nb_Champion))+
      geom_bar(fill = mycolors[8],stat = "identity")+
      coord_flip()+
      theme_fivethirtyeight()+
      theme(legend.position = "none")+
      ggtitle("Champion du monde")+
      scale_fill_viridis_d(option = "C")
    ggplotly(p)
  })
  
  #---------- Annees historiques -----------#
  #-- Saison --#
  output$plot_top2 <- renderPlotly({
    pilot_year <- f1%>%
      filter(year==input$annee_hist)
    
    top2 <- pilot_year %>%
      group_by(pilot)%>%
      select(date, pilot, points)%>%
      mutate(pointsCumule=cumsum(points))%>%
      arrange(desc(pointsCumule))%>%
      distinct(pilot)%>%
      head(2)
    
    ty <- pilot_year%>%group_by(pilot)%>%
      select(date, pilot, points)%>%
      arrange(date)%>%
      mutate(pointsCumule=cumsum(points))%>%
      filter(pilot %in% top2$pilot)%>%
      ggplot(aes(x=date, y=pointsCumule, col=pilot))+
      geom_line(size=1.5)+
      geom_point(size=2, col="black",alpha=.5)+
      theme_fivethirtyeight()+
      theme(legend.position = "bottom")+
      labs(title=paste("Saison", pilot_year$year, sep=""),
           x = "Mois", y = "Points Cumulés", 
           subtitle="Concurrents au titre")
    ggplotly(ty)
  })
  
  #- Comparaison des équipiers -#
  output$bar_comp <- renderPlot({
    equipiers <- f1 %>%
      filter(year==input$annee_hist) %>%
      group_by(pilot) %>%
      mutate(Points_Cumules=cumsum(points), 
             Q3=sum(grid<=10), 
             Podiums=cumsum(positionOrder<=3)) %>%
      arrange(desc(Points_Cumules)) %>%
      slice(1) %>%
      select(pilot, constructor, Points_Cumules, Q3, Podiums) %>%
      arrange(constructor)
    
    
   # com <- 
      ggplot(equipiers) +
      geom_bar(aes(x=pilot, y=Points_Cumules, fill="green"),
               stat = "identity")+
      geom_bar(aes(x=pilot, y=Q3, fill="red"),
               stat = "identity")+
      geom_bar(aes(x=pilot, y=Podiums),
               stat = "identity")+
      facet_wrap(~constructor, scales = "free")+
      theme_fivethirtyeight()+
      theme(legend.position = "bottom")+
      labs(title="Comparaison des équipiers", x="Pilote")+
      scale_fill_discrete(labels=c("Points Cumulés","Qualifié en Q3","Podiums"))+
      coord_flip()
    #com <- ggplotly(com)
  })
  
  output$comapar <- renderDT({
    equipiers <- f1 %>%
      filter(year==input$annee_hist) %>%
      group_by(pilot) %>%
      mutate(Points=cumsum(points), 
             Q3=sum(grid<=10), 
             Podiums=cumsum(positionOrder<=3)) %>%
      arrange(desc(Points)) %>%
      slice(1) %>%
      select(pilot, constructor, Points, Q3, Podiums) %>%
      arrange(constructor)
    DT::datatable(equipiers, options = list(searching=FALSE))
  })
  
  #- Nationalite -#
  output$barplot_nation <- renderPlotly({
    pp <- f1 %>% distinct(pilot, nationality) %>%
      group_by(nationality) %>%
      count()%>%
      filter(n>=input$nb_nationality)%>%
      ggplot(aes(x=reorder(nationality, n),y=n)) +
      geom_bar(aes(col= nationality), stat = "identity") +
      #scale_color_viridis_d()
      theme_fivethirtyeight()+
      theme(legend.position = "none")+
      labs(title="Nombre de pilote par pays",
           y="Nombre de pilotes", x="Pilote")+
      coord_flip()
    
    ggplotly(pp)
  })

  
  #--------------- Constructeurs --------------#
  output$barplot_cons <- renderPlotly({
   vc <- f1 %>%
     filter(positionOrder==1) %>%
     group_by(constructor, circuitRef) %>%
     summarise(count = n()) %>%
     mutate(nbWinsConst = sum(count)) %>%
     filter(nbWinsConst>input$nb_vict_cons) %>%
     ggplot(aes(x=reorder(constructor, nbWinsConst),y= count)) +
     geom_bar(aes(fill=circuitRef),stat='identity')+
     coord_flip()+
     theme_fivethirtyeight()+
     theme(legend.position = "none")+
     scale_fill_viridis_d(option = "C")+
     labs(title="Nombre de victoire par Constructeur",
          y="Nombre de victoire", x="Constructeur")
   
   ggplotly(vc)
  })
  
  
  output$circo_plot <- renderPlot({
    pc <- f1%>%
      filter(positionOrder==1) %>%
      select(constructor, pilot) %>%
      group_by(constructor, pilot) %>%
      summarise(count=n()) %>%
      arrange(desc(count))%>%
      head(input$lpc) 
    
    set.seed(18)
    par(mar=rep(1,4))
    chordDiagram(pc,annotationTrack = "grid",preAllocateTracks = 1)
    circos.track(track.index = 1, panel.fun = function(x, y)  {
      xlim = get.cell.meta.data("xlim")
      ylim = get.cell.meta.data("ylim")
      sector.name = get.cell.meta.data("sector.index")
      circos.text(
        mean(xlim), 
        ylim[1], 
        sector.name, 
        facing = "clockwise", 
        niceFacing = TRUE, 
        adj = c(0, .5))
      
    }, bg.border = NA)
  })
  
  #--------------- Analyses --------------#
  #- Circuit par année -#
  output$carte <- renderHighchart({
    circuit_year <- f1 %>%
      filter(year==input$circ_year) %>%
      distinct(circuitRef, .keep_all = T) 
    
    highchart() %>%
      hc_add_series_map(worldgeojson, 
                        circuit_year, 
                        value = "year", 
                        joinBy = c('name','country'))  %>% 
      hc_colors(c("darkorange", "darkgray")) %>% 
      hc_colorAxis(stops = color_stops()) %>% 
      hc_title(text = "Carte des Grands Prix") %>% 
      hc_subtitle(text = "Par Année")
  })
  
  output$c_year <- renderDT({
    f1 %>%
      filter(year==input$circ_year) %>%
      arrange(date) %>%
      select(1:3, date, pilot, constructor) %>%
      distinct(circuitRef, .keep_all = T) 
  })
  
  output$summary <- renderPrint({
    f1 %>% 
      select_if(is.numeric) %>%
      summary()
  })
  
  output$all_circuit <- renderDT({
    f1 %>%
      group_by(circuitRef, location, country) %>%
      distinct(year,circuitRef, .keep_all =T) %>%
      summarise(nb=n()) %>%
      arrange(desc(nb)) 

  })
  #--------------- Data --------------#  
  output$formule1 = renderDT(f1)

}


shinyApp(ui = ui, server = server)

