library(dplyr)
library(ggplot2)
library(shiny)
library(shinycssloaders)
library(shinythemes)
#library(readxl)

#Import Data
load("prepped_app_data.RData")

year_choices <- sort(unique(dat_all$Year))
group_choices <- sort(unique(dat_all$Group))

button_color_css <- "
#DivCompClear, #FinderClear, #EnterTimes{
/* Change the background color of the update button
to blue. */
background: DodgerBlue;
/* Change the text size to 15 pixels. */
font-size: 15px;
}"
# Define UI
ui <- fluidPage(
  
  #Navbar structure for UI
  navbarPage("PSSA Results", theme = shinytheme("cerulean"),
             tabPanel("About", fluid = TRUE, icon = icon("info-circle"),
                      fluidRow(
                        column(6,
                               #br(),
                               h4(p("Welcome to the PSSA visualization.")),
                               h5(p("This dashboard exists to provide insight into school and district level PSSA results."),
                                  p("Data can be explored at grade or graduating class level."),
                                  p("The information in this dashboard is intended for exploration only - for official PSSA results and reports please visit PA.gov."),
                                  p("Please direct questions to Lian Hortensius (lian.hortensius@gmail.com)."),
                               )),
                        column(6,
                               h4(
                                 p("Data from ",
                                   a("PA.gov PSSA Results",
                                     href = "https://www.pa.gov/agencies/education/data-and-reporting/assessment-reporting")))
                        )
                      )
             ),
             tabPanel("Grade Level", fluid = TRUE, icon = icon("calendar-week"),
                      tags$style(button_color_css),
                      # Sidebar layout with a input and output definitions
                      sidebarLayout(
                        sidebarPanel(
                          
                          titlePanel("Show me..."),
                          #shinythemes::themeSelector(),
                          fluidRow(
                            # Select which Species to plot
                            selectInput(inputId = "SD",
                                               label = "School District:",
                                               choices = SD_choices,
                                               selected = NULL,
                                        selectize = TRUE,
                                           multiple = FALSE)),
                            # Set Time Range (want people to be able to choose a subset)
                            selectInput(inputId = "Year",
                                        label = "Years:",
                                        choices = year_choices,
                                        selected = year_choices,
                                        multiple = TRUE),
                          selectInput(inputId = "Grade",
                                      label = "Grade:",
                                      choices = 3:8,
                                      selected = 3,
                                      multiple = FALSE),
                          selectInput(inputId = "OutputVar",
                                      label = "Show percent of students scoring:",
                                      choices = c("Proficient or Advanced", "Advanced"),
                                      selected = "Proficient or Advanced",
                                      multiple = FALSE),
                          selectInput(inputId = "StudentGroup",
                                      label = "Student Group:",
                                      choices = group_choices,
                                      selected = "All Students",
                                      multiple = FALSE),
                        ),
                        mainPanel(
                          withSpinner(plotOutput(outputId = "gradeplotFinder"))
                          )
                      )
                      ),
             tabPanel("Class Level", fluid = TRUE, icon = icon("calendar-week"),
                      tags$style(button_color_css),
                      # Sidebar layout with a input and output definitions
                      sidebarLayout(
                        sidebarPanel(
                          
                          titlePanel("Show me..."),
                          #shinythemes::themeSelector(),
                          fluidRow(
                            # Select which Species to plot
                            selectInput(inputId = "c_SD",
                                        label = "School District:",
                                        choices = SD_choices,
                                        selected = NULL,
                                        selectize = TRUE,
                                        multiple = FALSE)),
                          selectInput(inputId = "c_ClassGrade",
                                      label = "Grade:",
                                      choices = 3:8,
                                      selected = 3:8,
                                      multiple = TRUE),
                          # Set Classes (want people to be able to choose a subset)
                          selectInput(inputId = "c_Classof",
                                      label = "Classes of:",
                                      choices = min(dat_all$Year + 4):max(dat_all$Year + 9),
                                      selected = min(dat_all$Year + 4):max(dat_all$Year + 9),
                                      multiple = TRUE),
                          selectInput(inputId = "c_Subject",
                                      label = "Subject:",
                                      choices = c("English Language Arts", "Math", "Science"),
                                      selected = "English Language Arts",
                                      multiple = FALSE),
                          selectInput(inputId = "c_OutputVar",
                                      label = "Show percent of students scoring:",
                                      choices = c("Proficient or Advanced", "Advanced"),
                                      selected = "Proficient or Advanced",
                                      multiple = FALSE),
                          selectInput(inputId = "c_StudentGroup",
                                      label = "Student Group:",
                                      choices = group_choices,
                                      selected = "All Students",
                                      multiple = FALSE),
                          
                        ),
                        mainPanel(
                          withSpinner(plotOutput(outputId = "classplotFinder"))
                        )
                      )
             )
             )
  )
  

# Define server
server <- function(input, output, session) {
  
  output$gradeplotFinder <- renderPlot({
    SD_dat <- dat_all %>% subset(`District Name` %in% input$SD) %>%
      subset(Grade==input$Grade) %>% subset(Group==input$StudentGroup) %>%
      subset(Year %in% input$Year)
    County_select <- unique(toupper(SD_dat$County))
    County_select <- County_select[!is.na(County_select)]
    
    # Comparison set:
    # All of PA
    # Relevant district
    
    dat_PA_summ <-
      dat_all_state %>%
      subset(Group==input$StudentGroup) %>%
      subset(Grade == input$Grade)%>%
      subset(Year %in% input$Year)
    # For County comparison, use district level data because it is more complete than school level data
    dat_AC_summ <- dat_all_district %>%
      subset(Grade == input$Grade) %>%
      subset(Group == input$StudentGroup)%>%
      subset(Year %in% input$Year) %>%
      subset(toupper(County) %in% County_select) %>%
      subset(!is.na(`Percent Proficient`)) %>%
      group_by(Subject, Year, Grade) %>%
      summarize(Number_Scored = sum(`Number Scored`),
                Number_Advanced = sum(`Number Scored`*`Percent Advanced`/100),
                `Percent Advanced` = Number_Advanced/Number_Scored*100,
                Number_Proficient_and_above = sum(`Number Scored`*`Percent_Proficient_and_above`/100),
                `Percent_Proficient_and_above` = Number_Proficient_and_above/Number_Scored*100)
    dat_PA_summ[,"School Name"] <- ".State: PA"
    dat_AC_summ[,"School Name"] <- paste0(".County: ", County_select)
    
    plotdat_comb <- rbind(dat_AC_summ,
                          dat_PA_summ,
                          SD_dat)
    if(input$OutputVar=="Proficient or Advanced"){
      plotdat_comb$OutputVar <- plotdat_comb$Percent_Proficient_and_above
    } else if(input$OutputVar=="Advanced"){
      plotdat_comb$OutputVar <- plotdat_comb$`Percent Advanced`
    } else{
      print("No outputvar")
    }
    
    p <- ggplot(plotdat_comb,
                aes(x=Year, 
                    y=OutputVar,
                    col=`School Name`)) +
      facet_wrap(~Subject) +
      geom_point() +
      geom_smooth(se=FALSE)+
      scale_x_continuous(breaks=c(2015, 2017, 2019, 2021, 2023, 2025)) +
      ggtitle(paste0("Grade ", input$Grade, " PSSA Scores in ", input$SD)) +
      ylab(paste0("Percent ", input$OutputVar)) +
      theme_bw()
    p
    
    })
  
  output$classplotFinder <- renderPlot({
    SD_dat <- dat_all %>% subset(`District Name` %in% input$c_SD) %>%
      subset(Group==input$c_StudentGroup)
    County_select <- unique(toupper(SD_dat$County))
    County_select <- County_select[!is.na(County_select)]
    
    # Comparison set:
    # All of PA
    # Relevant district
    
    dat_PA_summ <-
      dat_all_state %>%
      subset(Group==input$c_StudentGroup)
    # For County comparison, use district level data because it is more complete than school level data
    dat_AC_summ <- dat_all_district %>%
      subset(Group==input$c_StudentGroup)%>%
      subset(toupper(County) %in% County_select) %>%
      subset(!is.na(`Percent Proficient`)) %>%
      group_by(Subject, Year, Grade) %>%
      summarize(Number_Scored = sum(`Number Scored`),
                Number_Advanced = sum(`Number Scored`*`Percent Advanced`/100),
                `Percent Advanced` = Number_Advanced/Number_Scored*100,
                Number_Proficient_and_above = sum(`Number Scored`*`Percent_Proficient_and_above`/100),
                `Percent_Proficient_and_above` = Number_Proficient_and_above/Number_Scored*100)
    dat_PA_summ[,"School Name"] <- ".State: PA"
    dat_AC_summ[,"School Name"] <- paste0(".County: ", County_select)
    
    plotdat_comb <- rbind(dat_AC_summ,
                          dat_PA_summ,
                          SD_dat)
    plotdat_comb$Class_Of <- plotdat_comb$Year + (12-as.numeric(plotdat_comb$Grade))
    
    if(input$c_OutputVar=="Proficient or Advanced"){
      plotdat_comb$OutputVar <- plotdat_comb$Percent_Proficient_and_above
    } else if(input$c_OutputVar=="Advanced"){
      plotdat_comb$OutputVar <- plotdat_comb$`Percent Advanced`
    } else{
      print("No outputvar")
    }
    
    p <- ggplot(plotdat_comb %>% subset(Subject==input$c_Subject) %>%
             subset(Grade %in% input$c_ClassGrade) %>%
             subset(Class_Of %in% input$c_Classof),
           aes(x=Grade, 
               y=OutputVar,
               col=`School Name`,
               group=interaction(`School Name`,Class_Of),
               alpha=Class_Of)) +
      #    facet_wrap(~`School Name`) +
      geom_point() +
#      stat_smooth (geom="line", span=0.5) +
      geom_line(alpha=.1) +
      geom_smooth(se=FALSE, aes(group=`School Name`, lwd=I(2)))+
      ggtitle(paste0(input$c_Subject, " PSSA Scores in ", input$c_SD)) +
      ylab(paste0("Percent ", input$c_OutputVar)) +
      theme_bw()
    p
    
  })
}
# Run the application
shinyApp(ui = ui, server = server)