setwd("D:/Books/Project")


library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(highcharter)
library(DT)
library(broom)
library(plotly)
library(haven)
library(readxl)
library(dplyr)
library(ggplot2)
library(sf)
library(MASS)
library(httr)
library(jsonlite)

path_stunted<-"./www/stunted.jpeg"
variable_image<-"./www/variable.png"


mal_distribution<-read.csv("./www/mal_distribution.csv")
residense<-read.csv("./www/residense.csv")
wealth_index<-read.csv("./www/wealth_index.csv")
region_both<-read.csv("./www/region_both.csv")
District1 <- sf::st_read(dsn = "./www", layer = "District1")
east_africa <- sf::st_read(dsn = "./www", layer = "east_africa")
Distribution<-read.csv("./www/Distribution.csv")
kids_full_complete<-read.csv("./www/kids_full_complete.csv")
stunting_data <- read_xlsx("./www/stunting rate.xlsx")
Forcasted_data<-read.csv("./www/Forcasted_data.csv")

District1<-dplyr::rename(District1,Malnutrition=Mlntrtn)
District1<-dplyr::rename(District1,Stunting=Stuntng)
District1<-dplyr::rename(District1,District=Distrct)
District1 <- st_transform(District1, 32736) # UTM Zone 36S (Rwanda)
east_africa <- st_transform(east_africa, 32736)

logit_model2<-glm(malnutrition~b11+b4+child_age_cat+bord+h11+h22+h31+v190+v106+bmi_cat+smoker_any+violence+
                    micronutrient_deficiency+mother_age_cat+v502+v714+hv206+household_aca+hv025+hv009+hv237+sh112aa+hv024,
                  data = kids_full_complete,
                  family = binomial(link = "logit"))

kids_full_complete <- na.omit(kids_full_complete)  # remove rows with any NA
### the second model is going to help me iterate to the final important variable
step_model <- stepAIC(logit_model2, direction = "both")
summary(step_model) 

colors<- c("#034742","#2ca02c","#092CA0", "#431d85", "#570631","#9e086f","#87CEEB","#add8e6","#FFA500","#1f77b4")

###From manipulation anemia level among women age 15-49 and anemia level among children children 6–59 months are anemic
Anemia<-data.frame(Year=c(2015,2020),
                   children=c(35.85,36.58),
                   women=c(18.43,12.55))
women_mul<-data.frame(Year=c(2015,2020),
                      Thin=c(6.08,5.78),
                      Overweight_obese=c(23.14,27.14),
                      obese=c(4.27,5.96))
####From manipulation let create malnutrition indicators for Both DHS
maln_indic<-data.frame(Stuntuted=c(38.3,33.34),
                       Wasted=c(2.45,1.18),
                       Underweight=c(9.2,7.52),
                       Year=c(2015,2020))


# AI Assistant Function
Sys.setenv(COHERE_API_KEY = "Ja8wVJFaQKE6EsbB5N1Y3tTXVRRfsan7tCs1CVeB")
ask_cohere <- function(query) {
  api_key <- Sys.getenv("COHERE_API_KEY")
  
  if (is.null(api_key) || api_key == "") {
    return("Error: API key not set. Please contact administrator.")
  }
  
  url <- "https://api.cohere.ai/v1/chat"
  
  body <- list(
    model = "command-r-08-2024",
    message = query,
    preamble = "You are a helpful assistant specialized in malnutrition in Rwanda. Provide brief, clear answers focusing on SDG2 and NST2. Keep responses concise and evidence-based.",
    max_tokens = 400,
    temperature = 0.3
  )
  
  tryCatch({
    res <- httr::POST(
      url,
      httr::add_headers(
        "Authorization" = paste("Bearer", api_key),
        "Content-Type" = "application/json"
      ),
      body = jsonlite::toJSON(body, auto_unbox = TRUE),
      timeout(30)
    )
    
    if (res$status_code != 200) {
      return("API error - please try again")
    }
    
    out <- httr::content(res, "parsed")
    return(out$text)
    
  }, error = function(e) {
    return("Error - please try again")
  })
}

###Invalid color in background of box: grey. Valid colors are: red, yellow, aqua, blue, light-blue, green, navy, teal, olive, lime, orange, fuchsia, purple, maroon, black, gray.

ui0<-dashboardPage(
  dashboardHeader(title = " RWANDA MALNUTRITION TRACKER ",titleWidth = 600,
                  tags$li(
                    class = "dropdown"
                    
                  ),
                  tags$li(class="dropdown",tags$a(href="https://www.linkedin.com/in/fabrice-niyogisubizo-66a826284?utm_source=share&utm_campaign=share_via&utm_content=profile&utm_medium=android_app", icon("linkedin"), "myprofile",target="_blanck")),
                  tags$li(class="dropdown",tags$a(href="https://www.instagram.com/fabrice__gisubizo?utm_source=qr&igsh=MXY1NGZtdmt0dHh0aQ==", icon("instagram"),"myprofile",target="_blanck")),
                  tags$li(class="dropdown",tags$a(href="https://github.com/Fabrickato77/Fabrickato77",icon("github"),"source code",target="_blanck"))
  ),
  dashboardSidebar(
    sidebarMenu(id="sidebarmenu",
                menuItem(text = "Background",tabName = "Background",icon = icon("book-open")),
                menuItem("Dashboard",icon = icon("dashboard"),
                         menuSubItem("Problem Visualisation",tabName ="dashboard1",icon =icon("line-chart")),
                         menuSubItem("Geospartial Analysis",tabName ="dashboard2",icon =icon("globe") )
                ),
                menuItem(text ="Risk Assessment", icon = icon("calculator"),
                         menuSubItem("Risk prediction",tabName ="assessment",icon = icon("search") ),
                         menuSubItem("Variable Destribution",tabName = "Destribution",icon = icon("chart-bar"))),
                menuItem(text = "Forecasting Next DHS", tabName = "forecast", icon = icon("chart-line")),
                menuItem(text = "Recommendation",tabName ="recommendation",icon = icon("compass") ),
                menuItem(text = "AI Assistant",tabName = "Assistant",icon = icon("robot"),badgeLabel = "AI",badgeColor = "green")
                
    ) ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Active tab color */
        .sidebar-menu > li.active > a {
          background-color: #0056b3 !important;  /* Blue */
          color: white !important;
        }

        /* Hover color */
        .sidebar-menu > li > a:hover {
          background-color: #3399FF !important;  /* Light blue */
          color: white !important;
        }
        
        /* Sub tab - active */
        .treeview-menu > li.active > a {
          background-color: #2ca02c !important;  /* darker blue */
          color: white !important;
        }

        /* Sub tab - hover */
        .treeview-menu > li > a:hover {
          background-color: #66b3ff !important;  /* lighter blue */
          color: white !important;
        }
      "))
    ),
    tabItems(
      #first tab
      tabItem(tabName = "Background",
              tabBox(id="t1",width = 12,
                     tabPanel("Introduction",icon =icon("address-card"),
                              shiny::fluidRow(
                                column(width = 7,imageOutput("stunted"),
                                       tags$br(),
                                       tags$a("Captured at Nyaruguru"),align="center"),
                                column(width = 4,tags$br(),
                                       tags$p("Micronutrient deficiencies and stunting are persistent public health concerns worldwide. According to the World Health Organization (WHO), more than 149 million children under five were stunted in 2020, with the burden highest in low- and middle-income countries (WHO, 2021). In Rwanda, this problem is still big. About one in three children under five are stunted, especially in rural areas. Women also face health problems from not getting enough nutrients, like iron. The government has started programs such as giving cows to poor families and promoting fortified foods, but some families are still left behind. This project uses data to show where the problems are worse in Rwanda. By finding the high-risk areas and groups, the dashboard can help leaders and health workers make better plans to fight stunting and improve nutrition.",
                                              style = "background-color: #87CEEB; padding: 10px; border-radius: 8px;"))
                                
                              )
                     ),
                     tabPanel("Datasets",icon = icon("database"),
                              shiny::fluidRow(
                                column(width = 12,
                                       h4("Access to Dataset I have used",style = "font-size: 22px;"),
                                       tags$ul(style = "font-size: 18px;",
                                               tags$li(tags$a(href="https://microdata.statistics.gov.rw/index.php/catalog/4",
                                                              "Rwanda Demographic and Health Survey 2010", target="_blank")),
                                               tags$li(tags$a(href="https://microdata.statistics.gov.rw/index.php/catalog/68",
                                                              "Rwanda Demographic and Health Survey 2015", target="_blank")),
                                               tags$li(tags$a(href="https://microdata.statistics.gov.rw/index.php/catalog/98",
                                                              "Rwanda Demographic and Health Survey 2020", target="_blank")),
                                               tags$li(tags$a(href="https://data.who.int/indicators/i/A5A7413/5F8A486",
                                                              "World Health Statistics 2022",target="_blank"))
                                               
                                       )
                                )
                              )
                     )
              )
              
      ),
      tabItem(
        tabName = "dashboard1",
        shiny::fluidRow(
          shinydashboardPlus::box(title ="Trend in average stunting rate among children under 5 years of the Rwanda",
                                  highchartOutput("ts_trendstunt",height = 450),
                                  status = "success",
                                  collapsible = T,
                                  width = 12
          )),
        shiny::fluidRow(
          shinydashboardPlus::box(title = "Nutrition Indicators",
                                  status = "info",
                                  collapsible = T,
                                  width = 6,
                                  selectInput("pa_year", "Select Year:",
                                              choices = c(2015, 2020), selected = 2015),
                                  highchartOutput("mal_ind", height = "400px")
          ),
          shinydashboardPlus::box(title = "Malnutrition Distribution",
                                  status = "success",
                                  collapsible = T,
                                  selectInput("prob", "Select Year:",
                                              choices = c(2015, 2020), selected = 2015),
                                  highchartOutput("problem",height = "400px")
                                  
          )),
        shiny::fluidRow(
          shinydashboardPlus::box(title = "How anemia vary among children aged 5 years and reproductive women aged 15-49 ?",
                                  status = "success",
                                  collapsible = T,
                                  collapsed = T,
                                  selectInput("anemia_year","select year:",
                                              choices = c(2015,2020),selected = 2015),
                                  highchartOutput("anemia_plot", height = "400px")
                                  
          ),shinydashboardPlus::box(title = "Nutritional Challenges Among Women of Reproductive Age",
                                    status = "info",
                                    collapsible = T,
                                    collapsed = T,
                                    selectizeInput("year_choice_wr", "Select Year:",
                                                   choices =c(2015,2020), selected = 2015),
                                    highchartOutput("women_repro",height = "400px")
                                    
          )),
        shinydashboardPlus::box(title = NULL,
                                status = "info",
                                collapsible = FALSE,
                                width = 12,
                                solidHeader = T,
                                HTML("<p style='font-size:19px; color: #034742; text-align:center;'>
        Child malnutrition requires three indicators; Stunting, Wasting, and underweighting. 
        thats why this dashboard define Malnutrition variable among chlidren under age five as having at least one indicator among three .
        </p>")
                                
        ),
        shiny::fluidRow(
          shinydashboardPlus::box(title = "How Urban–Rural Disparities in Child Nutrition varies ?",
                                  status = "info",
                                  collapsible = T,
                                  selectInput("res_indicator","Select Indicators",
                                              choices = c("Malnutrition","Stunted"),selected = "Malnutrition"),
                                  selectInput("res_year","Select Year",
                                              choices = c(2015,2020),selected = 2015),
                                  highchartOutput("residence_plot",height = "400px")
                                  
          ),
          shinydashboardPlus::box(title = "How Child nutrition vary accross wealth index ?",
                                  status = "success",
                                  collapsible = T,
                                  selectInput("indicator_select4","Select Indicator:",
                                              choices = c("Malnutrition","Stunted"),selected ="Malnutrition" ),
                                  selectInput("pa_year4","Select Year",
                                              choices = c(2015,2020),selected = 2015),
                                  highchartOutput("wealth_plot",height = "400px")
                                  
          ))
        
      ),
      tabItem(tabName ="dashboard2",
              shiny::fluidRow(
                shinydashboardPlus::box(title = "How is mulnutrition among children under five across districts in Rwanda ?",
                                        status = "info", collapsible = T,width = 12,
                                        selectInput("indicator_choice","Select Indicator:",
                                                    choices=c("Malnutrition","Stunting"),
                                                    selected = "Malnutrition"),
                                        selectInput("year_choice","Select DHS Year:",
                                                    choices = c(2015,2020),
                                                    selected = 2020),
                                        plotlyOutput("mal_map",height = 450)
                                        
                )
              ),
              shiny::fluidRow(
                shinydashboardPlus::box(title = "Top 10 Districts with Highest Malnutrition among childrens under five years",
                                        status = "success",collapsible = T,collapsed = T,
                                        selectInput("indicator_choice1","Select Indicator:",
                                                    choices = c("Malnutrition","Stunting"),
                                                    selected = "Malnutrition"),
                                        selectInput("year1_choice","Select Year:",
                                                    choices =c(2015,2020),
                                                    selected = 2020),
                                        plotlyOutput("top10_plot",height = 350)
                                        
                ),
                shinydashboardPlus::box(title = "What are the high Risk Region ?",
                                        status = "info",collapsible = T, collapsed = T,
                                        selectInput("indicator_choice2","Select Indicator:",
                                                    choices = c("Malnutrition","Stunting"),
                                                    selected = "Malnutrition"),
                                        selectInput("year2_choice","Select Year:",
                                                    choices =c(2015,2020),
                                                    selected = 2020),
                                        plotlyOutput("region",height = 350)
                )
              ),
              shiny::fluidPage(
                shinydashboardPlus::box(title ="East Africa: Stunting, Overweight & Anaemia Hotspots",
                                        status = "info",
                                        collapsible = T,
                                        width = 12,
                                        selectInput("indicator5", "Select Indicator:",
                                                    choices = c("Stunting in Children" = "stuntng",
                                                                "Overweight in Children" = "ovrwght",
                                                                "Anaemia in Women" = "anminwm"),
                                                    selected = "stunting"),
                                        plotlyOutput("eastafrica_map",height = 500)
                                        
                                        
                ))
              
              
      ),tabItem(tabName = "assessment",
                title = tags$h2("CHILD MALNUTRITION RISK ASSESSMENT BASED ON SOCIO-ECONOMIC AND HEALTH FACTORS",
                                style = "text-align: center; color: royalblue;"),
                sidebarLayout(
                  sidebarPanel(
                    numericInput("b4", "Sex of child", value = 1, min = 1, max = 2),
                    numericInput("child_age_cat", "Current age category of child", value = 0, min = 0, max = 5),
                    numericInput("bord", "Birth order", value = 1, min = 1, max = 12),
                    numericInput("h11", "Had diarrhea in last 2 weeks", value = 0, min = 0, max = 1),
                    numericInput("h22", "Fever in last 2 weeks", value = 0, min = 0, max = 1),
                    numericInput("v106", "Mother's education", value = 0, min = 0, max = 3),
                    numericInput("bmi_cat", "Mother's BMI category", value = 0, min = 0, max = 3),
                    numericInput("violence", "Violence against women", value = 0, min = 0, max = 1),
                    numericInput("v190", "Wealth index", value = 1, min = 1, max = 5), 
                    numericInput("hv025", "Type of place of residence", value = 1, min = 1, max = 2),
                    numericInput("hv237", "Safe water drinking", value = 0, min = 0, max = 1),
                    numericInput("sh112aa", "Cleanliness of toilet facility", value = 1, min = 0, max = 1),
                    numericInput("hv024", "Region ", value = 1, min = 1, max = 5),
                    numericInput("mother_age_cat", "Mother's age category", value =0, min = 0, max = 4),
                    numericInput("smoker_any","Smoke with any method",value = 0,min = 0,max = 1),
                    numericInput("household_aca","age of head of household category",value = 0,min = 0,max = 2),
                    
                    actionButton("predict_btn", "Predict Probability of Malnutrition", 
                                 style = "color: white; background-color: #4169e1; border-color: purple;")
                  ),
                  mainPanel(tags$h3("Predicted Malnutrition Risk",
                                    style = "color:#092CA0 ; font-weight: bold;"),
                            textOutput("prediction_result"),
                            shinydashboardPlus::box(title = "Summary of orginal logistic model used",
                                                    status = "info",
                                                    collapsible = T,
                                                    collapsed = T,
                                                    width = 12,
                                                    DT::dataTableOutput("model_summary_table1")),
                            shinydashboardPlus::box(title = "Summary statistics for most important factor Logistic model",
                                                    status = "primary",
                                                    collapsible = T,
                                                    collapsed = T,
                                                    width = 12,
                                                    DT::dataTableOutput("model_summary_table2"),
                                                    background = "aqua",
                                                    solidHeader = T
                                                    
                            ),
                            shinydashboardPlus::box(title = "Variable description",
                                                    status = "success",
                                                    collapsible = T,
                                                    width = 12,
                                                    shiny::imageOutput("variables",width = 500)
                                                    
                            )   
                            
                  )
                )
                
      ),
      tabItem(tabName = "Destribution",
              shiny::fluidRow(
                shinydashboardPlus::box(title = "Binary Vriables effects on Malnutrition Probability",
                                        status = "info",
                                        collapsible = T,
                                        width = 12,
                                        highchartOutput("Binary_Distribution")
                )),
              shiny::fluidRow(
                shinydashboardPlus::box(title = "Effect of Birth order on Malnutrition Probability",
                                        status = "primary",
                                        collapsible = T,
                                        width = 6,
                                        collapsed = T,
                                        highchartOutput("birth_order",height = "550px")
                ),
                shinydashboardPlus::box(title = "Effect of child age category on malnutrition probability",
                                        status = "info",
                                        collapsible = T,
                                        width = 6,
                                        plotOutput("Child_category",height = "550px")
                                        
                )),
              shiny::fluidRow(
                shinydashboardPlus::box(title = "Effect of Mother's education on malnutrition probability",
                                        status = "info",
                                        collapsible = T,
                                        width = 6,
                                        highchartOutput("mother_education",height = "500px")),
                
                shinydashboardPlus::box(title = "Effect of mother's Body mass index on malnutrition Probability",
                                        status = "warning",
                                        collapsible = T,
                                        width = 6,
                                        collapsed = T,
                                        highchartOutput("mother_BMI1",height = "500px")
                                        
                )),
              shiny::fluidRow(
                shinydashboardPlus::box(title = "Effect of mother's age category on malnutrition Probability",
                                        status = "success",
                                        collapsible = T,
                                        width = 6,
                                        highchartOutput("mother_age1",height = "500px")
                                        
                ),
                shinydashboardPlus::box(title = "Effect of householdr's age category on malnutrition Probability",
                                        status = "success",
                                        collapsible = T,
                                        width = 6,
                                        highchartOutput("household_age_cat",height = "500px")
                                        
                ))
              
      ),
      tabItem(tabName = "forecast",
              shiny::fluidRow(
                shinydashboardPlus::box(title = "FORECASTING THE RATE OF STUNTING FOR NEXT DHS",
                                        status = "purple",
                                        width = 12,
                                        highchartOutput("forecast_plot",height = "500px")
                                        
                ),
                shinydashboardPlus::box(title = "forecasted rate",
                                        status = "info",
                                        collapsible = T,
                                        collapsed = T,
                                        width = 6,
                                        DT::DTOutput("Forecasted")
                ))
              
      ),tabItem(
        tabName = "recommendation",
        shinydashboardPlus::box(
          width = 12,
          collapsible = FALSE,
          title = tags$h3("CRITICAL OBSERVATIONS"),
          status = "purple",
          solidHeader = FALSE,
          HTML("
  <div style='color: #020303; background-color: #00aeef; font-size: 18px; padding: 10px; border-radius: 5px;'>
    <p>From the analysis of child malnutrition in Rwanda, we see that stunting and undernutrition are driven by both child-level and household-level factors. Based on the logistic regression results, here are the key takeaways:</p>
    <ul>
      <li>Older children (12–59 months) are at higher risk compared to infants (0–5 months).</li>
      <li>Higher birth order (e.g., 4th child and above) increases malnutrition risk.</li>
      <li>Recent illnesses such as diarrhea and fever strongly raise the likelihood of malnutrition.</li>
      <li>Children from poorer households and those living in rural areas are more vulnerable.</li>
      <li>Mother’s education level and healthy BMI significantly reduce malnutrition risk.</li>
      <li>Younger mothers (teens has less than 20 years) are more likely to have malnourished children.</li>
      <li>Unsafe water sources and unclean toilet facilities are strongly linked to malnutrition.</li>
      <li>Domestic violence against women shows a positive association with child malnutrition.</li>
      <li>Regions differ, with some showing higher malnutrition risks than others, especialy northern province in 2020 second one is west where Ngororero live.</li>
    </ul>
    <p>These findings highlight the multifaceted drivers of malnutrition and the need for coordinated interventions.</p>
  </div>
")
        ),
        shiny::fluidRow(
          shinydashboardPlus::box(
            title = NULL,
            width = 12,
            solidHeader = TRUE,
            status = "info",
            collapsible = FALSE,
            background = "olive",
            style = "border: none; box-shadow: none;",
            HTML("<p style='font-size:18px; color: #112A46; text-align:center;'>
        Tackling child malnutrition requires a multi-sector approach. 
        Our model identifies key drivers and shows how risk factors interact at child, household, and community levels.
        </p>")
          )
        ),
        shinydashboardPlus::box(
          width = 12,
          collapsible = FALSE,
          title = tags$h3("MY RECOMMENDATIONS"),
          status = "primary",
          solidHeader = FALSE,
          HTML("
  <div style='color: #F8F9FC; background-color: #092CA0; font-size: 18px; padding: 10px; border-radius: 5px;'>
    <p>After analyzing the root causes of malnutrition, and building a predictive model of malnutrition risk, we recommend the following interventions across sectors:</p>
    <ul>
      <li><b>Health sector:</b> Strengthen community health programs to prevent and treat diarrhea and fever; provide maternal nutrition support, especially for underweight and young mothers.</li>
      <li><b>Agriculture & WASH(Water, Sanitation, Hygiene):</b> Scale up nutrition-sensitive agriculture (home gardens, livestock); invest in safe drinking water and improved sanitation, especially in rural areas.</li>
      <li><b>Education:</b> Increase female education access; expand awareness campaigns on child feeding, hygiene, and breastfeeding.</li>
      <li><b>Social Protection:</b> Address domestic violence as part of community sensitization to improve household resilience.</li>
      <li><b>Regional focus:</b> Target high-risk regions and rural areas with integrated health, nutrition, and WASH interventions.</li>
    </ul>
    <p>These interventions, when combined, can help reduce child malnutrition and improve Rwanda’s progress toward NST2(STUNTING and MALNUTRITION) SDG 2 (Zero Hunger).</p>
  </div>
") 
        )
      ),
      tabItem(
        tabName = "Assistant",
        shiny::fluidRow(
          shinydashboardPlus::box(
            title = "Malnutrition Rwanda AI Assistant",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            collapsible = FALSE,
            tags$div(
              style = "padding: 10px;",
              textInput("user_query", "Ask about malnutrition in Rwanda:", 
                        placeholder = "e.g., What causes stunting? How does SDG2 relate to Rwanda?"),
              actionButton("ask", "Ask AI", class = "btn-primary"),
              br(), br(),
              uiOutput("chat_response")
            )
          )
        ),
        shiny::fluidRow(
          shinydashboardPlus::box(
            title = "Example Questions",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            collapsible = TRUE,
            collapsed = FALSE,
            tags$div(
              style = "font-size: 18px;",
              tags$ul(
                tags$li("What are the main causes of malnutrition in Rwanda?"),
                tags$li("How does SDG2 relate to Rwanda's nutrition goals?"),
                tags$li("What is NST2 and how does it address malnutrition?"),
                tags$li("What are stunting rates in Rwanda?"),
                tags$li("How has malnutrition changed in Rwanda over time?"),
                tags$li("What interventions work best for reducing stunting?")
              )
            )
          ),
          box(title = "Download Manuscript", status = "success", solidHeader = TRUE, width = 6,
              p("Here you can download the manuscript that explains the data manipulation process."),
              downloadButton("download_r","Download Manuscript (R)",icon = shiny::icon("download")),
              br(),br()
              
          )
        )
      )
      
    ),tags$footer(
      tags$div(
        style = "
      position: fixed;
      bottom: 0;
      width: 100%;
      background-color: lightblue;   /* changed here */
      padding: 10px;
      border-top: 1px solid #ddd;
      display: flex;
      justify-content: space-between;
      color: #333;
    ",
        tags$span("NISR Project: Fabrice Gisubizo"),
        tags$span("Fabrice Gisubizo")
      )
    )
  )
)

server0<-function(input,output){
  ##in introduction tab second tab panel
  output$stunted<-renderImage({
    list(
      src=path_stunted,
      contentType = "image/jpeg",  # adjust to png/jpeg accordingly
      width = 500,
      height = 350
    )
  },deleteFile = FALSE)
  output$ts_trendstunt<-renderHighchart({highchart() %>%
      hc_chart(type = "line") %>% 
      hc_add_series(
        data = stunting_data,
        type = "line",
        hcaes(x = Year, y = Stunting)
      ) %>%
      hc_xAxis(title = list(text = "DHS Years")) %>%
      hc_yAxis(min = 0, max = 100,title = list(text = "Rate of stunting"))
  })
  output$mal_ind <- renderHighchart({
    df <- subset(maln_indic, Year == input$pa_year) %>%
      tidyr::pivot_longer(cols = -Year, names_to = "Indicator", values_to = "Value")
    
    highchart() %>%
      hc_chart(type = "bar") %>%
      hc_title(text = paste("Malnutrition Indicators in", input$pa_year)) %>%
      hc_xAxis(categories = df$Indicator,
               title = list(text = "Indicators")) %>%
      hc_yAxis(title = list(text = "Percentage")) %>%
      hc_add_series(name = "Percentage", data = df$Value,
                    showInLegend = FALSE,
                    dataLabels = list(enabled = TRUE, format = "{point.y:.2f}%")) %>%
      hc_plotOptions(series = list(dataLabels = list(enabled = TRUE)))
  })
  output$problem <- renderHighchart({
    # Filter by selected year from dashboard input
    df <- mal_distribution%>%dplyr::filter(Year == input$prob)
    
    highchart() %>%
      hc_chart(type = "column") %>%
      hc_title(text = paste("Malnutrition Severity in Children -", input$pa_year)) %>%
      hc_xAxis(categories = df$malnutrition_cat, title = list(text = "Malnutrition Severity")) %>%
      hc_yAxis(title = list(text = "Proportion of Children (%)"), labels = list(format = "{value}%")) %>%
      hc_add_series(
        name = "Proportion",
        data = df$prop * 100,  #because my prop is 0-1
        colorByPoint = TRUE,
        colors = c("#2ca02c", "#092CA0", "#431d85", "#9e086f")
      ) %>%
      hc_tooltip(pointFormat = '{point.y:.1f}%')
  })
  output$anemia_plot <- renderHighchart({
    df <- Anemia %>%
      dplyr::filter(Year == input$anemia_year) %>%
      tidyr::pivot_longer(cols = -Year, names_to = "Group", values_to = "Value")
    
    # named map so it's explicit
    my_colors_named <- c(children = "#2ca02c", women = "#092CA0")
    # build color vector in the same order as df$Group
    colors_vec <- unname(my_colors_named[df$Group])
    
    highchart() %>%
      hc_chart(type = "bar") %>%          
      hc_title(text = paste("Anemia Levels in", input$anemia_year)) %>%
      hc_xAxis(categories = df$Group, title = list(text = "Group")) %>%
      hc_yAxis(title = list(text = "Percentage")) %>%
      hc_add_series(name = "Percentage", data = df$Value, showInLegend = FALSE) %>%
      hc_colors(colors_vec) %>%              # colors per bar in order
      hc_plotOptions(series = list(
        colorByPoint = TRUE,                 # use hc_colors for each bar
        dataLabels = list(enabled = TRUE, format = "{point.y:.1f}%")
      ))
  })
  output$women_repro <- renderHighchart({
    df <- women_mul %>%
      dplyr::filter(Year == input$year_choice_wr) %>%
      tidyr::pivot_longer(cols = -Year, names_to = "Indicator", values_to = "Value")
    
    highchart() %>%
      hc_chart(type = "bar") %>%
      hc_xAxis(categories = df$Indicator, title = list(text = "Indicators")) %>%
      hc_yAxis(title = list(text = "Percentage")) %>%
      hc_add_series(
        data = df$Value,
        name = paste("Women Reproductive Age -", input$year_choice_wr),
        colorByPoint = TRUE,
        colors = c("#2ca02c", "#092CA0", "#87CEEB")
      ) %>%
      hc_title(text = paste("Nutritional Status of Women (15-49) in", input$year_choice_wr))
  })
  output$residence_plot <- renderHighchart({
    df_res <- residense %>% 
      dplyr::filter(Year == input$res_year) 
    
    # Pick indicator dynamically
    if (input$res_indicator == "Malnutrition") {
      residense_mal <- df_res %>%
        dplyr::select(residence, Malnutrition) %>%
        dplyr::rename(y = Malnutrition, name = residence)
      
      colors <- c("#2ca02c", "#9e086f")   # urban vs rural colors
      
    } else if (input$res_indicator == "Stunted") {
      residense_mal <- df_res %>%
        dplyr::select(residence, Stunted) %>%
        dplyr::rename(y = Stunted, name = residence)
      
      colors <- c("#092CA0", "#FFA500")   # urban vs rural colors 
    }
    
    # Build donut chart
    highchart() %>%
      hc_chart(type = "pie") %>%
      hc_title(text = paste(input$res_indicator, "by Residence (", input$res_year, ")", sep = " ")) %>%
      hc_plotOptions(
        pie = list(
          innerSize = '50%',   # donut hole
          dataLabels = list(enabled = TRUE, format = '{point.name}: {point.y:.1f}%')
        )
      ) %>%
      hc_add_series(
        name = "Percentage",
        data = list_parse(residense_mal),
        colors = colors
      )
  })
  output$wealth_plot <- renderHighchart({
    df <- wealth_index %>% dplyr::filter(Year == input$pa_year4)  # input$pa_year = year selector
    
    # Create empty highchart
    hc <- highchart() %>%
      hc_chart(type = "bar") %>%
      hc_title(text = paste("Children Nutrition by Wealth Index -", input$pa_year4)) %>%
      hc_xAxis(categories = df$Wealth_Index, title = list(text = "Wealth Index")) %>%
      hc_yAxis(title = list(text = "Percentage of Children"), labels = list(format = "{value}%")) %>%
      hc_tooltip(pointFormat = '{series.name}: {point.y:.1f}%<br/>', shared = TRUE)
    
    # Add series based on selected indicators
    if ("Malnutrition" %in% input$indicator_select4) {
      hc <- hc %>% hc_add_series(name = "Malnutrition", data = df$Malnutrition, color = "#092CA0")# 
    }
    if ("Stunted" %in% input$indicator_select4) {
      hc <- hc %>% hc_add_series(name = "Stunted", data = df$Stunted, color ="#2ca02c" )
    }
    
    hc
  })
  ## server for geospatial
  output$mal_map <- renderPlotly({
    req(input$indicator_choice, input$year_choice)
    
    mal_year <- District1 %>%
      dplyr::filter(Year == input$year_choice)
    
    # Choose variable based on indicator
    if (input$indicator_choice == "Malnutrition") {
      mal_year <- mal_year %>%
        dplyr::mutate(Percentage = Malnutrition,
                      Indicator = "Malnutrition")
    } else {
      mal_year <- mal_year %>%
        dplyr::mutate(Percentage = Stunting,
                      Indicator = "Stunting")
    }
    
    # Add tooltip text column
    mal_year <- mal_year %>%
      dplyr::mutate(tooltip_text = paste0(District, "<br>",
                                          Indicator, ": ",
                                          round(Percentage, 1), "%"))
    
    # Build map
    p <- ggplot(mal_year) +
      geom_sf(aes(fill = Percentage), color = "black", size = 0.2) +
      geom_sf_text(aes(label = District), size = 2, color = "black") +
      scale_fill_gradient(low = "green", high = "red",
                          name = paste0(unique(mal_year$Indicator), " %")) +
      theme_minimal() +
      labs(subtitle = "Green = lower, Red = higher") +
      theme(legend.position = "right",
            plot.subtitle = element_text(size = 10))
    
    ggplotly(p, tooltip = "tooltip_text")
  })
  output$top10_plot <- renderPlotly({
    req(input$indicator_choice1, input$year1_choice)
    
    # Ensure Year is numeric for filtering
    filtered_data <- District1 %>%
      dplyr::filter(as.numeric(Year) == as.numeric(input$year1_choice))
    
    # Defensive validation
    if (nrow(filtered_data) == 0 || all(is.na(filtered_data$Year))) {
      validate(need(FALSE, "No data available for this DHS year"))
    }
    
    # Choose indicator
    if (input$indicator_choice1 == "Malnutrition") {
      filtered_data <- filtered_data %>%
        dplyr::mutate(
          Percentage = Malnutrition,
          Indicator = "Malnutrition",
          BarColor = "#092CA0"
        )
    } else {
      filtered_data <- filtered_data %>%
        dplyr::mutate(
          Percentage = Stunting,
          Indicator = "Stunting",
          BarColor = "#2ca02c"
        )
    }
    
    # Keep only top 10
    filtered_data <- filtered_data %>%
      arrange(desc(Percentage)) %>%
      slice_head(n = 10)
    
    ploty3 <- ggplot(filtered_data,
                     aes(x = reorder(District, Percentage),
                         y = Percentage,
                         fill = BarColor,
                         text = paste0(District, "<br>", Indicator, ": ", round(Percentage, 1), "%"))) +
      geom_bar(stat = "identity", show.legend = FALSE) +
      scale_fill_identity() +
      coord_flip() +
      labs(x = "District",
           y = paste0(unique(filtered_data$Indicator), " %")) +
      theme_minimal(base_size = 11)
    
    ggplotly(ploty3, tooltip = "text")
  })
  
  output$region <- renderPlotly({
    # Filter by year
    df_year <- subset(region_both, Year == input$year2_choice)
    
    # Pick indicator column based on choice
    if (input$indicator_choice2== "Malnutrition") {
      df_year$Value <- df_year$Malnutrition   # make sure you have this col
      my_colors <- c("#092CA0","#87CEEB", "#570631","#2ca02c", "#9e086f")
    } else {
      df_year$Value <- df_year$Stunting       # make sure you have this col
      my_colors <- c("#2ca02c", "#431d85", "#87CEEB","#034742", "#9e086f")
    }
    
    # Pie chart
    
    plot_ly(df_year,
            labels = ~Region,
            values = ~Value,
            type = "pie",
            insidetextorientation = "radial",
            marker = list(colors = my_colors)) %>%
      layout(title = paste(input$indicator_choice2, "High Risk Regions in", input$year2_choice))
  })
  output$eastafrica_map <- renderPlotly({
    req(input$indicator5)
    
    # Add tooltip text column dynamically
    east_africa <- east_africa %>%
      dplyr::mutate(
        Value = .data[[input$indicator5]],
        tooltip_text = paste0("Country: ", ADM0_NA,
                              "<br>", input$indicator5, ": ",
                              round(.data[[input$indicator5]], 1), "%")
      )
    
    # Plot
    plot <- ggplot(east_africa) +
      geom_sf(aes(fill = Value), color = "black", size = 0.2) +
      geom_sf_text(aes(label = ADM0_NA), size = 2, color = "black") +
      scale_fill_gradient(low = "green", high = "red", na.value = "grey90") +
      labs(title = paste("East Africa -", input$indicator5)) +
      theme_minimal() +
      theme(
        legend.position = "right",
        plot.title = element_text(size = 16, face = "bold")
      )
    
    ggplotly(plot, tooltip = "tooltip_text")
  })
  
  ######## server for probability prediction
  observeEvent(input$predict_btn, {
    pred_data <- data.frame(
      b4 = input$b4,
      child_age_cat = input$child_age_cat,
      bord = input$bord,
      h11 = input$h11,
      h22 = input$h22,
      v106 = input$v106,
      bmi_cat = input$bmi_cat,
      violence = input$violence,
      v190 = input$v190,
      hv025 = input$hv025,
      hv237 = input$hv237,
      sh112aa = input$sh112aa,
      hv024 = input$hv024,
      mother_age_cat = input$mother_age_cat,
      smoker_any = input$smoker_any,
      household_aca = input$household_aca 
    )
    
    pred_prob <- predict(step_model, newdata = pred_data, type = "response")
    
    output$prediction_result <- renderText({
      paste0("Predicted probability of malnutrition: ", round(pred_prob * 100, 2), "%")
    })
  })
  output$model_summary_table1 <- DT::renderDataTable({
    broom::tidy(logit_model2) %>%
      dplyr::mutate(
        OR = exp(estimate),  # odds ratio
        `Lower 95%` = exp(estimate - 1.96 * std.error),
        `Upper 95%` = exp(estimate + 1.96 * std.error)
      ) %>%
      dplyr::select(term, estimate, std.error, statistic, p.value, OR, `Lower 95%`, `Upper 95%`)
  }, options = list(pageLength = 10, scrollX = TRUE))
  
  output$model_summary_table2 <- DT::renderDataTable({
    broom::tidy(step_model) %>%
      dplyr::mutate(
        OR = exp(estimate),  # odds ratio
        `Lower 95%` = exp(estimate - 1.96 * std.error),
        `Upper 95%` = exp(estimate + 1.96 * std.error)
      ) %>%
      dplyr::select(term, estimate, std.error, statistic, p.value, OR, `Lower 95%`, `Upper 95%`)
  }, options = list(pageLength = 10, scrollX = TRUE))
  
  output$variables<-renderImage({
    list(
      src=variable_image,
      contentType = "image/jpeg",  # adjust to png/jpeg accordingly
      width = 500,
      height = 900
    )
  },deleteFile = FALSE)
  #Distribution server
  
  output$Binary_Distribution<-renderHighchart({
    highchart() %>%
      hc_chart(type = "column") %>%
      hc_xAxis(categories = unique(Distribution$category)) %>%
      hc_yAxis(title = list(text = "Malnutrition (%)")) %>%
      hc_plotOptions(column = list(stacking = "normal")) %>%
      hc_colors(c("#2ca02c","#FFA500"))%>%
      hc_add_series(name = "No", data = Distribution$value[Distribution$group == "No"]) %>% 
      hc_add_series(name = "Yes", data = Distribution$value[Distribution$group == "Yes"])
    
  })
  output$birth_order<-renderHighchart({
    Birth_order1<-kids_full_complete%>%
      dplyr::group_by(bord)%>%
      dplyr::summarise(rate=mean(malnutrition,na.rm = T)*100)
    highchart()%>%
      hc_chart(type="bar")%>%
      hc_colors("#1f77b4")%>%
      hc_xAxis(categories=Birth_order1$bord)%>%
      hc_yAxis(title=list(text="Malnutrition (%)"))%>%
      hc_add_series(name="rate",Birth_order1$rate)
  })
  
  output$Child_category<-renderPlot({
    age_child<-kids_full_complete%>%
      dplyr::group_by(child_age_cat)%>%
      dplyr::summarise(rate=mean(malnutrition,na.rm = T)*100)
    ggplot(age_child,aes(x=child_age_cat,y=rate,fill = as.factor(child_age_cat)))+
      geom_bar(stat = "identity",position = "dodge")+
      labs(x="Age category",y="Malnutrition",
           title = "Effect of Child Category in Months on Malnutrition",fill="Age category")+
      scale_fill_manual(
        values = c("#092ca0","#1f77b4","#509e2f","#FFA500", "#9e086f"),
        labels=c("0–5 months(0)","6–11 months(1)","12–23 months(2)","24–35 months(3)","36–59 months(4)")
      )
  })
  output$mother_education<-renderHighchart({
    mother_ed<-kids_full_complete%>%
      dplyr::group_by(v106)%>%
      dplyr::summarise(rate=mean(malnutrition,na.rm = T)*100)
    mother_ed$category<-c("No education","Primary","Secondary","Higher")
    highchart()%>%
      hc_chart(type="column")%>%
      hc_xAxis(categories= as.factor(mother_ed$category) )%>%
      hc_yAxis(title=list(text="Malnutrition (%)"))%>%
      hc_add_series(name="probability",
                    data=list_parse(
                      data.frame(
                        y = mother_ed$rate,
                        color = c("#092ca0", "#FFA500", "#509e2f", "#1f77b4")
                      )))
  })
  output$mother_BMI1<-renderHighchart({
    mother_BMI<-kids_full_complete%>%
      dplyr::group_by(bmi_cat)%>%
      dplyr::summarise(rate=mean(malnutrition,na.rm = T)*100)
    mother_BMI$category<-c("Underweight (<18.5)","Normal (18.5–24.9)","Overweight (25–29.9)" ,"Obese (30+)")
    highchart()%>%
      hc_chart(type="column")%>%
      hc_xAxis(categories= mother_BMI$category )%>%
      hc_yAxis(title=list(text="Malnutrition (%)"))%>%
      hc_add_series(name="probability",
                    data=list_parse(
                      data.frame(
                        y = mother_BMI$rate,
                        color = c("#092ca0", "#87CEEB","#add8e6", "#1f77b4")
                      )))
  })
  output$mother_age1<-renderHighchart({
    mother_age<-kids_full_complete%>%
      dplyr::group_by(mother_age_cat)%>%
      dplyr::summarise(rate=mean(malnutrition,na.rm = T)*100)
    mother_age$category<-c("<20 years","20–29 years","30–39 years" ,"40–49 years")
    highchart()%>%
      hc_chart(type="bar")%>%
      hc_xAxis(categories=mother_age$category)%>%
      hc_yAxis(title=list(text="Malnutrition (%)"))%>%
      hc_add_series(name="probability",
                    data=list_parse(
                      data.frame(
                        y = mother_age$rate,
                        color = c("#092ca0", "#87CEEB","#add8e6", "#1f77b4")
                      )))
  })
  output$household_age_cat<-renderHighchart({
    hosehold_age<-kids_full_complete%>%
      dplyr::group_by(household_aca)%>%
      dplyr::summarise(rate=mean(malnutrition,na.rm = T)*100)
    hosehold_age$category<-c("<30 years","30-50 years","50+ years")
    highchart()%>%
      hc_chart(type="bar")%>%
      hc_xAxis(categories=hosehold_age$category)%>%
      hc_yAxis(title=list(text="Malnutrition (%)"))%>%
      hc_add_series(name="probability",
                    data=list_parse(
                      data.frame(
                        y = hosehold_age$rate,
                        color = c("#1f77b4", "#FFA500", "#509e2f")
                      )))
  })
  
  ### server for forecasting 
  output$forecast_plot <- renderHighchart({
    
    # Fit linear model for forecast
    fit_lm <- lm(Stunting ~ Year, data = stunting_data)
    
    # Future years (next DHS rounds)
    future <- data.frame(Year = c(2025, 2030))
    preds <- predict(fit_lm, newdata = future, interval = "prediction")
    future <- cbind(future, preds)
    
    # Combine observed + forecast for plotting
    hc_data <- data.frame(
      Year = c(stunting_data$Year, future$Year),
      Stunting = c(stunting_data$Stunting, future$fit),
      Type = c(rep("Observed", nrow(stunting_data)), rep("Forecast", nrow(future)))
    )
    
    # Error bar data for prediction interval
    errorbar_data <- lapply(1:nrow(future), function(i) {
      list(future$Year[i], future$lwr[i], future$upr[i])
    })
    
    # Plot
    highchart() %>%
      hc_xAxis(title = list(text = "Year")) %>%
      hc_yAxis(title = list(text = "Stunting Rate (%)")) %>%
      hc_add_series(hc_data, "line", hcaes(x = Year, y = Stunting, group = Type)) %>%
      hc_add_series(data = errorbar_data, type = "errorbar", name = "Prediction Interval") %>%
      hc_colors(c("#092CA0", "#9e086f"))
    
  })
  output$Forecasted<-renderDataTable({Forcasted_data})
  
  # AI Assistant Observer
  observeEvent(input$ask, {
    query <- trimws(input$user_query)
    
    if (nchar(query) == 0) {
      output$chat_response <- renderUI({
        tags$div(
          style = "color: red; padding: 10px;",
          "Please enter a question."
        )
      })
      return()
    }
    
    # Show loading message
    output$chat_response <- renderUI({
      tags$div(
        style = "color: blue; padding: 10px; font-style: italic;",
        "Thinking... Please wait."
      )
    })
    
    # Get the answer
    answer <- ask_cohere(query)
    
    # Display the response
    output$chat_response <- renderUI({
      tags$div(
        style = "background: #f8f9fa; padding: 15px; border-radius: 7px; border-left: 6px solid #2E8B57; margin: 12px 0;",
        tags$strong("Q: ", query),
        tags$br(),
        tags$br(),
        tags$strong("A: "),
        answer
      )
    })
  })
  output$download_r <- downloadHandler(
    filename = function() { "Projec1.R" },
    content = function(file) {
      file.copy("www/Projec1.R", file)
    })
}

shinyApp(ui=ui0,server = server0)
|

