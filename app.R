library(shiny)
library(tidyverse)
library(data.table)
library(plotly)
library(shinyWidgets)
library(shinydashboard)
library(DBI)
library(smartabaseR)
library(httr2)
library(readr)
library(scales)
library(rmarkdown)

################################################################################

# Helpers #
cDir <- '/srv/shiny-server'
shiny::addResourcePath('www', '/srv/shiny-server/www')
options(shiny.host = '0.0.0.0')
options(shiny.port = 80)

LUDIS_KEY <- Sys.getenv("LUDIS_API_TOKEN")
dataset_id <- "90c3600"

# Function for the API call and CSV read
get_ludis_csv <- function(filename, dataset_id, 
                          dataset_url = "https://prod-backend.ludisanalytics.com/v2/api/ludisurl/%s?filePath=%s") {
  url_file <- sprintf(dataset_url, dataset_id, filename)
  resp <- request(url_file) |> 
    req_headers(`x-api-key` = LUDIS_KEY) |> 
    req_perform()
  print(paste("Reading:",filename))
  fread(I(resp_body_string(resp)))
}

# Ensure dplyr functions are not masked by stats, signal, or data.table
filter <- dplyr::filter
lag <- dplyr::lag

source("report_helpers.R")
source("biomechanics_profile_helpers.R")
init_dashboard_db()
report_benchmarks <- readr::read_csv("data/report_card_benchmarks.csv", show_col_types = FALSE)
report_comments   <- load_practitioner_comments()

###############################################################################

# Load Master Athlete Reference List (single source of truth) #
Athletes_master <- get_ludis_csv('athletes.csv',dataset_id) %>%
  mutate(athlete_id = as.character(athlete_id))

Club_list <- Athletes_master %>%
  mutate(sex = ifelse(toupper(substr(as.character(sex), 1, 1)) == "M", "Male", "Female"))
Athlete_ID <- Club_list %>% select(athlete_id, name)

###############################################################################

# Load Physiology Profile Data (from Rowing_Dashboard.db SQLite) #
db <- load_athlete_profile()

db <- left_join(db, Club_list, by = "name", suffix = c("", ".y")) %>% 
  mutate(sex = coalesce(sex, sex.y)) %>% select(-sex.y)

# Build physiology dataset from db (Rowing_Dashboard.db)
physiology_csv <- db %>%
  mutate(
    date = to_date(date),
    test = case_when(
      Test == "2000" ~ "2000 m erg",
      Test == "5000" ~ "5000 m erg",
      Test == "30minR20" ~ "30R20 distance",
      Test == "2mmol" ~ "LT1 power",
      Test == "4mmol" ~ "LT2 power",
      TRUE ~ as.character(Test)
    ),
    unit = case_when(
      test %in% c("2000 m erg", "5000 m erg") ~ "s",
      test == "30R20 distance" ~ "m",
      test %in% c("LT1 power", "LT2 power") ~ "W",
      TRUE ~ ""
    ),
    value = case_when(
      test %in% c("2000 m erg", "5000 m erg") ~ time_to_sec(Time_or_Split),
      test == "30R20 distance" ~ round(1800 * 500 / time_to_sec(Split)),
      test %in% c("LT1 power", "LT2 power") ~ as.numeric(Power),
      TRUE ~ as.numeric(Power)
    )
  ) %>%
  dplyr::filter(!is.na(value), !is.na(test), !is.na(date)) %>%
  select(athlete_id, date, test, unit, value) %>%
  distinct(athlete_id, date, test, .keep_all = TRUE) %>%
  arrange(athlete_id, date, test)

# Build lactate dataset from db 2mmol/4mmol
lactate_csv <- db %>%
  dplyr::filter(Test %in% c("2mmol", "4mmol"), !is.na(Power)) %>%
  mutate(
    date = to_date(date),
    power_w = as.numeric(Power),
    lactate_mmol = ifelse(Test == "2mmol", 2.0, 4.0)
  ) %>%
  select(athlete_id, date, power_w, lactate_mmol) %>%
  distinct(athlete_id, date, power_w, lactate_mmol, .keep_all = TRUE) %>%
  arrange(athlete_id, date, lactate_mmol)

# Load RA Benchmarks #
benchmark_lookup <- read.csv("data/Dashboard_benchmarks.csv")

# Canonical Rowing Boat Classes
CANONICAL_BOAT_CLASSES <- c(
  "LM1X", "LW1X", "LM2X", "LW2X", "LM4X", "LW4X", "LM4-", "LW4-",
  "M1X", "W1X", "M2X", "W2X", "M2-", "W2-", "M2+", "W2+",
  "M4X", "W4X", "M4-", "W4-", "M4+", "W4+",
  "M8+", "W8+",
  "CM1X", "CW1X",
  "PR1M1X", "PR1W1X", "PR2Mix2X", "PR3M1X", "PR3W1X", "PR3Mix2X", "PR3Mix4+"
)

# Load Biomechanics Benchmarks, Metadata & Domestic Races (from SQLite DBs)
SBS_ave           <- load_biomech_benchmarks()
Bio_MetaData      <- load_biomech_metadata()
domestic_races_db <- load_domestic_races()

###############################################################################

### Import Data ###

## AMS Download ##

# Credentials #
ams_un <- Sys.getenv("AMS_UN")
ams_un <- "damien.o'meara"
ams_pw <- Sys.getenv("AMS_PW")
ams_url <- "ams.ausport.gov.au/nswis/"

# Function for the query to DB using Club_list to filter Names
fetch_ams_event_data <- function(form_name, days_back = 5, url = ams_url, 
                                 username = ams_un, password = ams_pw, 
                                 club_names = Club_list$Name) {
  sb_get_event(
    form = form_name, 
    date_range = sb_date_range(days_back, "years"), 
    url = url, 
    username = username, 
    password = password, 
    filter = sb_get_event_filter(user_key = "about", user_value = club_names)
  )
}

# Step 1: Trunk Testing #
AMS_Trunk <- fetch_ams_event_data(form_name = "NSWIS - Rowing - MSK/Trunk Testing")

df_trunk <- AMS_Trunk %>% rename(Name = about) %>% 
  mutate(date = as.Date(start_date, format = "%d/%m/%Y")) %>% 
  select(date, name,`Prone Hold (Biering-Sorensen test)`,`Supine Endurance`,
         `Side Hold Left`,`Side Hold Right`) %>% 
  rename(`Prone Endurance` = `Prone Hold (Biering-Sorensen Test)`,
         `Left Side Hold` = `Side Hold Left`,
         `Right Side Hold` = `Side Hold Right`)

########################

# Save for report card #
trunk_csv <- df_trunk %>% 
  pivot_longer(cols = c("Prone Endurance","Supine Endurance",
                        "Left Side Hold","Right Side Hold"),
               names_to = "test", values_to = "value") %>%
  mutate(unit = "s")
trunk_csv <- left_join(trunk_csv,Athlete_ID,by="name")

#########################

df_trunk <- left_join(df_trunk, Club_list, by = "name")
gender_means <- df_trunk %>%
  dplyr::filter(!is.na(date), !is.na(sex)) %>%
  dplyr::group_by(sex) %>%
  dplyr::summarise(
    `Prone Endurance` = mean(`Prone Endurance`, na.rm = TRUE),
    `Supine Endurance` = mean(`Supine Endurance`, na.rm = TRUE),
    `Left Side Hold` = mean(`Left Side Hold`, na.rm = TRUE),
    `Right Side Hold` = mean(`Right Side Hold`, na.rm = TRUE),
    name = "Squad Mean",
    club = NA_character_,
    .groups = "drop"
  )

df_trunk <- dplyr::bind_rows(df_trunk, gender_means)


# Step 2: Strength Testing #
AMS_Strength <- fetch_ams_event_data(form_name = "NSWIS - Rowing - Strength Testing")

df_strength <- AMS_Strength %>% rename(name = about) %>% 
  mutate(date = as.Date(start_date, format = "%d/%m/%Y")) %>% 
  select(date, name, `Squat (kg)`,`Bench Pull (kg)`,`Deadlift (kg)`,
         `Bench Press (kg)`,`Pull/ Chin Ups (reps)`)

########################

# Save for report card #
metric_list <- data.frame(test = c("Squat", "Bench Pull","Deadlift","Bench Press", "Pull/ Chin Ups"),
                          unit = c("kg", "kg", "kg", "kg", "reps"))

strength_csv <- df_strength %>% 
  pivot_longer(cols = any_of(starts_with(metric_list$test)),
               names_to = "test", values_to = "value") %>%
  mutate(
    test = str_remove(test, regex("\\s*\\(\\s*(kg|reps)\\s*\\)\\s*$", ignore_case = TRUE)))

strength_csv <- left_join(strength_csv,metric_list,by="test")
strength_csv <- left_join(strength_csv,Athlete_ID,by="name")

########################

df_strength <- left_join(df_strength, Club_list, by = "name") %>% 
  dplyr::filter(!is.na(club)) %>% 
  rename_with(~ gsub(" \\(kg\\)", "", .)) %>% 
  rename_with(~ gsub(" \\(reps\\)", "", .))

strength_gender_means <- df_strength %>%
  group_by(sex) %>%
  summarise(
    across(c(Squat, `Bench Pull`, Deadlift, `Bench Press`,`Pull/ Chin Ups`), 
           \(x) mean(x, na.rm = TRUE)),
    name = "Squad Mean",
    date = as.Date(NA))

df_strength <- bind_rows(df_strength, strength_gender_means)


# Step 3: MSK Screening
AMS_MSK <- fetch_ams_event_data(form_name = "Rowing - MSK Screening")
metric_list <- data.frame(test = c("Thoracic Rotation","Active Slump",
                                   "Thomas Hip Extension",
                                   "Hip Flexion","Hip Internal Rotation",
                                   "Ankle Dorsiflexion","Active Knee Extension Left","Active Knee Extension Right",
                                   "Sit & Reach","Long Sit Rockover"),
                          unit = c("°","°",
                                   "°",
                                   "°","°",
                                   "°","°",
                                   "°",
                                   "cm","cm"),
                          region = c("Thoracic / Rib", "Lumbar / Pelvis",
                                     "Hip",
                                     "Hip","Hip",
                                     "Knee / Ankle",
                                     "Knee / Ankle","Knee / Ankle",
                                     "Lumbar / Pelvis","Lumbar / Pelvis"))
                                     
df_MSK <- AMS_MSK %>% rename(name = about) %>% 
  mutate(date = as.Date(start_date, format = "%d/%m/%Y")) %>% 
  select(date, name, starts_with(metric_list$test)) %>%
  select(-contains("strength"))

########################

# Save for report card #
MSK_csv <- df_MSK %>% 
  pivot_longer(cols = any_of(starts_with(metric_list$test)),
               names_to = "test", values_to = "value") %>%
  mutate(
    Side = case_when(
      str_detect(test, regex("\\bRight\\b", ignore_case = TRUE)) ~ "right",
      str_detect(test, regex("\\bLeft\\b", ignore_case = TRUE))  ~ "left",
      TRUE ~ "left"),
    test = str_remove(test, regex("\\s+(Left|Right)\\b", ignore_case = TRUE))) %>%
  pivot_wider(names_from = Side,
              values_from = value,
              values_fn = ~ dplyr::first(na.omit(.x)))
MSK_csv <- left_join(MSK_csv,metric_list,by="test")
MSK_csv <- left_join(MSK_csv,Athlete_ID,by="name")

########################

df_MSK <- left_join(df_MSK, Club_list, by = "name") %>% 
  dplyr::filter(!is.na(club))

MSK_gender_means <- df_MSK %>%
  group_by(sex) %>%
  summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE)),
            name = "Squad Mean",
            date = as.Date(NA))

df_msk <- bind_rows(df_MSK, MSK_gender_means)


# Step 4: Force Decks Trials

# Connect to NSWIS Database #
username_db <- Sys.getenv("username")
password_db <-  Sys.getenv("password")
ludis_db <-  Sys.getenv("ludis_ip")

# Function for the query NSWIS Database
fetch_DB_data <- function(Database, Driver = "ODBC Driver 18 for SQL Server", 
                          Server = ludis_db, UID = username_db, PWD = password_db, TSC = 'yes') {
  DBI::dbConnect(odbc::odbc(),
                       Driver = Driver,
                       Server = Server,
                       Database = Database,
                       UID = username_db,
                       PWD = password_db,
                       TrustServerCertificate = TSC
                       )
}

## Query Database for Athlete & Session Data ##
mydb <- fetch_DB_data("nswis_dw")
DBdirectory <- "dbo"
Col_list <- "about, start_date, Test_Type, Metric, Value"
query <- paste0("SELECT ",Col_list," FROM ",DBdirectory, ".Force_Decks_Flow")

df_FDecks <- DBI::dbGetQuery(mydb,query) %>% 
  dplyr::filter(about %in% Club_list$name) %>%
  rename(name = about) %>%
  mutate(date = as.Date(start_date, format = "%d/%m/%Y")) %>%
  fill(`Test_Type`, .direction = "down")

########################

# Save for report card #

metric_list <- data.frame(Metric = c("Concentric Impulse","Concentric Mean Force", 
                                     "Max Jump Height (Imp-Mom)","Peak Power"),
                          unit = c("Nm","N","cm", "W"))

FDecks_csv <- df_FDecks %>% 
  dplyr::filter(Test_Type == "CMJ",
                Metric %in% metric_list$Metric) %>% 
  mutate(test = paste(Test_Type,Metric)) %>% 
  rename(value = "Value")

FDecks_csv <- left_join(FDecks_csv,metric_list,by="Metric")
FDecks_csv <- left_join(FDecks_csv,Athlete_ID,by="name")
FDecks_csv <- FDecks_csv %>% select(date,name,test,value,unit,athlete_id)

strength_test <- bind_rows(strength_csv,FDecks_csv)

########################

df_FDecks <- left_join(df_FDecks, Club_list, by = "name") %>%
  dplyr::filter(!is.na(club))

FDecks_gender_means <- df_FDecks %>%
  group_by(sex,Test_Type,Metric) %>%
  summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE)),
            name = "Squad Mean",
            date = as.Date(NA), .groups = "drop_last") %>%
  dplyr::filter(!is.na(Value)) %>%
  dplyr::filter(!is.na(Test_Type))

df_FDecks <- bind_rows(df_FDecks, FDecks_gender_means)


# Step 5: Bridge Athletic Table #

## Query Database for Athlete & Session Data ##
#query <- paste0("SELECT * FROM ",DBdirectory, ".BridgeAthletic_Questionnaire")

#df_Bridge <- DBI::dbGetQuery(mydb,query) %>% 
#  dplyr::filter(about %in% Club_list$Name) %>% 
#  rename(Name = about) %>%
#  mutate(Date = as.Date(`Date of Data`, format = "%Y-%m-%d"))

# Step 6: Biomechanics Data

## Helpers ##
Bins <- c(19.5,20.9,24,28,32,36,40,50)
Bin_labels <- c("20","20-24","24-28","28-32","32-36","36-40",">40")

## Query Database for Athlete SBS data ##

# Connect to Database #
mydb <- fetch_DB_data("RowingDB")
DBdirectory <- "rowing_new"

## Query Database for Athlete, Session & Piece Data ##
query <- paste0("SELECT AthleteId,Name FROM ",DBdirectory, ".Athlete")
Athlete_list <- DBI::dbGetQuery(mydb,query)

## Athlete Session Data ##
query <- paste0("SELECT SessionAthleteId,SessionId,AthleteId,Position FROM ",
                DBdirectory, ".session_athlete")
Session_Athlete <- DBI::dbGetQuery(mydb,query) %>%
  rename(SeatPosition = Position)

## Session Data ##
query <- paste0("SELECT SessionId,Year,Month,Day,BoatClass,AgeGroup,Comments FROM ",
                DBdirectory, ".Session")
Session_data <- DBI::dbGetQuery(mydb,query)

## Piece Data ##
query <- paste0("SELECT SessionId,Rating,Pace,Comment,Wind,Stream FROM ",
                DBdirectory, ".Piece")
Piece_data <- DBI::dbGetQuery(mydb,query)

## Merge DB Tables into a single Meta data Table ##
Session_Athlete <- merge(Athlete_list,Session_Athlete,by='AthleteId')
MetaData <- merge(Session_Athlete,Session_data,by='SessionId')
MetaData <- merge(MetaData,Piece_data,by='SessionId')
MetaData <- MetaData %>%
  group_by(SessionId) %>%
  mutate(Crew = paste(Name, collapse = ", ")) %>%
  ungroup()
MetaData <- MetaData %>% 
  rename(name = Name) %>%
  mutate(Rate.Bin = cut(Rating, breaks = Bins, labels = Bin_labels),
         date = make_date(year = Year, month = Month, day = Day))

if (nrow(Bio_MetaData) == 0 && exists("MetaData") && nrow(MetaData) > 0) {
  Bio_MetaData <- MetaData %>% rename(Name = name)
}

################################################################################

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Rowing Dashboard", titleWidth = 230),
  dashboardSidebar(width = 230,
                   sidebarMenu(
                     img(src="www/nswis_logo.jpg", width = "100%"),
                     selectizeInput("club_ui", label = "Club", choices = ""),
                     hr(),
                     selectizeInput("athlete_ui", label = "Athlete", choices = "")
                   )
  ),
  dashboardBody(
    tabsetPanel(
      tabPanel("Benchmarks",
               h4(),
               box(title = "Profile", status = "primary", width = 10,
                   solidHeader = TRUE, collapsible = TRUE, height = "600px", 
                   plotlyOutput("spider", height = "500px"))
      ),
      tabPanel("On-Water",
               h4(),
               fluidRow(column(width = 3,
                               selectizeInput("set.Boat", 
                                              label = "Boat Class","", 
                                              choices = NULL, 
                                              width = "100%")),
                        column(width = 3,
                               selectizeInput("set.Rate", 
                                              label = "Stroke Rate","20", 
                                              choices = c("20","20-24","24-28",
                                                          "28-32","32-36",
                                                          "36-40",">40"),
                                              width = "100%"))),
               box(title = "Length", status = "success", 
                   solidHeader = TRUE, collapsible = TRUE, width = 10,
                   plotOutput("BoxPlot_Length", height = 140)),
               box(title = "Propulsion", status = "success", 
                   solidHeader = TRUE, collapsible = TRUE, width = 10,
                   plotOutput("BoxPlot_Propulsion", height = 140))
      ),
      tabPanel("MSK",
               h4(),
               selectInput("MSK_metric_ui", "Select Metric:", 
                           choices = c("All", "Thoracic Rotation", "Active Slump", 
                                       "Thomas Hip Extension", "Thomas Hip Abduction", 
                                       "Hip Flexion", "Hip Internal Rotation", 
                                       "Active Knee Extension", "Ankle Dorsiflexion", 
                                       "Sit & Reach", "Long Sit Rockover"),
                           selected = "All"),
               box(title = "Profile", status = "primary", 
                   solidHeader = TRUE, collapsible = TRUE, 
                   height = "500px", width = 10,
                   plotlyOutput("MSK_plot", height = "400px"))
      ),
      tabPanel("Trunk",
               h4(),
               selectInput("trunk_metric_ui", "Select Metric:", 
                           choices = c("All", "Prone Endurance", "Supine Endurance", 
                                       "Left Side Hold", "Right Side Hold"),
                           selected = "All"),
               box(title = "Profile", status = "primary", width = 10,
                   solidHeader = TRUE, collapsible = TRUE, height = "500px",
                   fluidRow(
                     column(width = 6, 
                            plotlyOutput("trunk_plot_left", height = "400px")),
                     column(width = 6, 
                            plotlyOutput("trunk_plot_right", height = "400px"))
                   ))
      ),
      tabPanel("Strength",
               h4(),
               selectInput("strength_metric_ui", "Select Metric:", 
                           choices = c("All", "Squat", "Bench Pull", "Deadlift", "Bench Press", "Pull/ Chin Ups"),
                           selected = "All"),
               box(title = "Profile", status = "primary", 
                   solidHeader = TRUE, collapsible = TRUE, 
                   height = "500px", width = 10,
                   plotlyOutput("strength_plot", height = "400px"))
      ),
      tabPanel("Force Decks",
               h4(),
               selectInput("FDecks_test_ui", "Select Test:", 
                           choices = c("All", "CMJ", "SJ","IMTP","ISOT","LCMJ"),
                           selected = "CMJ"),
               box(title = "Profile", status = "primary", 
                   solidHeader = TRUE, collapsible = TRUE, 
                   height = "600px", width = 10,
                   fluidRow(column(width = 10,
                                   plotlyOutput("FDecks_plot_left", width = "100%", height = "160px"))),
                   br(),
                   fluidRow(column(width = 10,
                                   plotlyOutput("FDecks_plot_mid", width = "100%", height = "160px"))),
                   br(),
                   fluidRow(column(width = 10,
                                   plotlyOutput("FDecks_plot_right", width = "100%", height = "160px")))
               )
      )
    )
  )
)

##############################################################################################

### Server ###
server <- function(input, output, session) {
  
  if(Club_version){
    clubs <- unique(Club_list$Club)
  } else{
    clubs <- c("all", sort(unique(db$Club)))
  }
  
  updateSelectizeInput(session, "club_ui", choices = clubs, server = TRUE)
  
  format_split <- function(x) {
    ifelse(is.na(x) | x == "No data","No data",sub("^0","", sub("^.* ","",x)))
  }
  
  filtered_db <- reactive({
    req(input$club_ui)
    if (input$club_ui == "all") db else db %>% filter(Club == input$club_ui)
  })
  
  observe({
    req(filtered_db())
    athlete_choices <- sort(unique(filtered_db()$Name))
    updateSelectizeInput(session, "athlete_ui", choices = athlete_choices, server = TRUE)
  })
  
  ### On-Water ###
  
  # Filter Biomechanics MetaData by Athlete Name #
  Athlete_ids <- reactive({ req(input$athlete_ui)
    MetaData %>% dplyr::filter(Name == input$athlete_ui) %>% 
      dplyr::filter(Rate.Bin == input$set.Rate) })
  
  observe({
    updateSelectizeInput(session, "set.Boat", 
                         choices = sort(unique(Athlete_ids()$BoatClass))) })
  
  # Query Biomechanics DB & Filter SBS Data by Athlete #
  filtered_SBS_athlete <- reactive({
    req(input$athlete_ui, input$set.Boat, Athlete_ids()$SessionId)
    
    Boat_ids <- reactive({Athlete_ids() %>% 
      dplyr::filter(BoatClass == input$set.Boat)})
    
    ids_session <- as.character(paste(Boat_ids()$SessionId, collapse = ","))
    ids_seatposition <- as.character(paste(Boat_ids()$SeatPosition, collapse = ","))
    
    ## Get Aperiodic Data ##
    query <- paste0("SELECT SessionId,SeatPosition,Side,SwivelPower,MinAngle,MaxAngle,
                    CatchSlip,FinishSlip,AngleMaxF,Angle07F FROM ",DBdirectory,
                    ".aperiodic_athlete_data WHERE SessionId IN (", ids_session, " & ", ids_seatposition , ")")
    Data <- DBI::dbGetQuery(mydb, query) %>% 
      mutate(Length = abs(MinAngle) + MaxAngle,
             EffectiveLength = Length-CatchSlip-FinishSlip,
             Side = str_replace(Side, "Port", "Stroke"),
             Side = str_replace(Side, "Stbd", "Bow")) %>% 
      rename(CatchAngle = MinAngle,
             FinishAngle = MaxAngle) %>%
      select(-CatchSlip,-FinishSlip)
    
    Data <- merge(Athlete_ids(),Data,by = c("SessionId","SeatPosition"))
    
    Data <- Data %>% 
      pivot_longer(cols = SwivelPower:EffectiveLength,
                   names_to = 'Metric',
                   values_to = 'Value')
    return(Data)
  })
  
  ## Length Metrics ##
  
  output$BoxPlot_Length <- renderPlot({
    
    validate(need(nrow(filtered_SBS_athlete()) > 0, 
                  "Please select an option to view the Graph."))
    
    Angle.Metrics <- c("EffectiveLength","CatchAngle","FinishAngle")
    Angle.Metrics_labels <- c("Effective Length","Catch Angle","Finish Angle")
    
    # Process Athlete Raw Data
    Data <- filtered_SBS_athlete() %>% 
      dplyr::filter(Metric %in% Angle.Metrics) %>% 
      mutate(Value = case_when(Metric == "CatchAngle" ~ Value*-1, TRUE ~ Value),
             Metric_ordered = factor(Metric, 
                                     levels = Angle.Metrics,
                                     labels = Angle.Metrics_labels))
    
    # Process Aggregated Benchmark Data
    Ave_data <- SBS_ave %>%
      dplyr::filter(BoatClass == input$set.Boat) %>%
      dplyr::filter(Rate.Bin == input$set.Rate) %>% 
      dplyr::filter(Metric %in% Angle.Metrics,
                    AgeGroup %in% c("SNR","U23")) %>% 
      mutate(Mean = case_when(Metric == "CatchAngle" ~ Mean * -1, TRUE ~ Mean),
             Metric_ordered = factor(Metric, 
                                     levels = Angle.Metrics,
                                     labels = Angle.Metrics_labels),
             Side = str_replace(Side, "Port", "Stroke Ave"),
             Side = str_replace(Side, "Stbd", "Bow Ave")) %>%
      mutate(label = paste(Side, AgeGroup)) %>%
      mutate(label = factor(label, 
                            levels = c("Bow Ave U23", "Bow Ave SNR",
                                       "Stroke Ave U23", "Stroke Ave SNR"))) %>%
      mutate(fill_group = case_when(
        str_detect(label, "SNR") ~ "SNR",
        str_detect(label, "U23") ~ "U23",
        TRUE ~ label))
    
    # Build the Side-by-Side Plot
    ggplot() + 
      # Left side: Athlete Raw Data Boxplot
      geom_boxplot(data = Data, 
                   aes(x = Side, y = Value, fill = Side), 
                   coef = 0, 
                   outliers = FALSE,
                   width = 0.6) +
      
      # Right side: Benchmark Mean +/- SD Ranges using crossbars
      geom_crossbar(data = Ave_data,
                    aes(x = label, 
                        y = Mean, 
                        ymin = Mean - SD, 
                        ymax = Mean + SD, 
                        fill = fill_group),
                    fatten = 2,       # Thickens the Mean line
                    width = 0.4, 
                    colour = "grey30") + 
      
      # Scaling and formatting
      scale_x_discrete(labels = label_wrap(width = 5),
                       guide = guide_axis(n.dodge = 1)) +
      scale_fill_manual(values = c("SNR" = "gold",
                                   "U23" = "lightblue",
                                   "Bow" = "lightgreen",
                                   "Stroke" = "red3")) +
      theme(text = element_text(size = 13), 
            legend.position = "none",
            axis.title.x = element_blank(), 
            axis.title.y = element_blank()) +
      facet_wrap(~ Metric_ordered, scales = "free_y", nrow = 1)
    
  })
  
  ## Propulsion Metrics ##
  
  output$BoxPlot_Propulsion <- renderPlot({
    
    validate(need(nrow(filtered_SBS_athlete()) > 0, 
                  "Please select an option to view the Graph."))
    
    Power.Metrics <- c("SwivelPower","Angle07F","AngleMaxF")
    Power.Metrics_labels <- c("Swivel Power","Angle @ 70% Force","Angle @ Max Force")
    
    # Process Athlete Raw Data
    Data <- filtered_SBS_athlete() %>% 
      dplyr::filter(Metric %in% Power.Metrics) %>%
      mutate(Value = case_when(Metric %in% c("Angle07F","AngleMaxF") 
                               ~ Value*-1, TRUE ~ Value)) %>% 
      mutate(Metric_ordered = factor(Metric, 
                                     levels = Power.Metrics,
                                     labels = Power.Metrics_labels))
    
    # Process Aggregated Benchmark Data
    Ave_data <- SBS_ave %>%
      dplyr::filter(BoatClass == input$set.Boat) %>%
      dplyr::filter(Rate.Bin == input$set.Rate) %>% 
      dplyr::filter(Metric %in% Power.Metrics,
                    AgeGroup %in% c("SNR","U23")) %>% 
      mutate(Mean = case_when(Metric %in% c("Angle07F","AngleMaxF") 
                              ~ Mean * -1, TRUE ~ Mean),
             Metric_ordered = factor(Metric, 
                                     levels = Power.Metrics,
                                     labels = Power.Metrics_labels),
             Side = str_replace(Side, "Port", "Stroke Ave"),
             Side = str_replace(Side, "Stbd", "Bow Ave")) %>%
      mutate(label = paste(Side, AgeGroup)) %>%
      mutate(label = factor(label, 
                            levels = c("Bow Ave U23", "Bow Ave SNR",
                                       "Stroke Ave U23", "Stroke Ave SNR"))) %>%
      mutate(fill_group = case_when(
        str_detect(label, "SNR") ~ "SNR",
        str_detect(label, "U23") ~ "U23",
        TRUE ~ label))
    
    # Build the Side-by-Side Plot
    ggplot() + 
      # Left side: Athlete Raw Data Boxplot
      geom_boxplot(data = Data, 
                   aes(x = Side, y = Value, fill = Side), 
                   coef = 0, 
                   outliers = FALSE,
                   width = 0.6) +
      
      # Right side: Benchmark Mean +/- SD Ranges using crossbars
      geom_crossbar(data = Ave_data,
                    aes(x = label, 
                        y = Mean, 
                        ymin = Mean - SD, 
                        ymax = Mean + SD, 
                        fill = fill_group),
                    fatten = 2,       # Thickens the Mean line
                    width = 0.4, 
                    colour = "grey30") + # Clean border for benchmark blocks
      
      # Scaling and formatting
      scale_x_discrete(labels = label_wrap(width = 5),
                       guide = guide_axis(n.dodge = 1)) +
      scale_fill_manual(values = c("SNR" = "gold",
                                   "U23" = "lightblue",
                                   "Bow" = "lightgreen",
                                   "Stroke" = "red3")) +
      theme(text = element_text(size = 13), 
            legend.position = "none",
            axis.title.x = element_blank(), 
            axis.title.y = element_blank()) +
      facet_wrap(~ Metric_ordered, scales = "free_y", nrow = 1)
    
  })
  
  ### Trunk ###
  
  filtered_df_trunk <- reactive({
    req(input$athlete_ui, input$trunk_metric_ui)
    
    ath_gender <- db %>% 
      filter(Name == input$athlete_ui) %>% 
      pull(Gender) %>% 
      unique()
    
    res <- df_trunk %>% 
      filter(Name == input$athlete_ui | (Name == "Squad Mean" & Gender == ath_gender)) %>%
      pivot_longer(cols = c(`Prone Endurance`, `Supine Endurance`, 
                            `Left Side Hold`, `Right Side Hold`),
                   names_to = "Metric", values_to = "value") %>%
      mutate(Legend_Label = paste(Name, ifelse(is.na(Date), "", as.character(Date)), sep = "<br>"))
    
    res <- res %>% 
      left_join(benchmark_lookup %>% 
                  filter(Gender == ath_gender), by = c("Metric" = "Test"))
    
    if (input$trunk_metric_ui != "All") {
      res <- res %>% filter(Metric == input$trunk_metric_ui)
    }
    
    res <- res %>% 
      mutate(Legend_Label = ifelse(Name == "Squad Mean", "Squad Mean",
                                   paste(Name, ifelse(is.na(Date), "", 
                                                         as.character(Date)), 
                                         sep = "<br>")),
             Metric_Wrapped = gsub(" ", "<br>", Metric))
    
    return(res)
  })
  
  
  ### MSK ###
  
  filtered_df_MSK <- reactive({
    req(input$athlete_ui, input$MSK_metric_ui)
    
    ath_gender <- db %>% 
      filter(Name == input$athlete_ui) %>% 
      pull(Gender) %>% 
      unique()
    
    res <- df_MSK %>% 
      filter(Name == input$athlete_ui | (Name == "Squad Mean" & Gender == ath_gender)) %>%
      pivot_longer(cols = -c("Date","Name","Club","Gender"),
                   names_to = "Metric", values_to = "value") %>%
      mutate(Legend_Label = paste(Name, ifelse(is.na(Date), "", as.character(Date)), sep = "<br>"),
              Metric = Metric %>%
                       sub(" (left|right)$", "", ., ignore.case = TRUE)) %>%
              group_by(Date,Name,Club,Gender,Metric) %>%
              summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE))
      )
    
    res <- res %>%
      left_join(benchmark_lookup %>% filter(Gender == ath_gender), 
                by = c("Metric" = "Test")) 
    
    if (input$MSK_metric_ui != "All") {
      res <- res %>% filter(grepl(input$MSK_metric_ui, Metric, fixed = TRUE))
    }
    
    res <- res %>% 
      mutate(Legend_Label = ifelse(Name == "Squad Mean", "Squad Mean",
                                   paste(Name, ifelse(is.na(Date), "", 
                                                         as.character(Date)), 
                                         sep = "<br>")),
             Metric_Wrapped = gsub(" ", "<br>", Metric))
    return(res)
  })
  
  
  ### Strength ###
  
  filtered_df_strength <- reactive({
    req(input$athlete_ui, input$strength_metric_ui)
    
    ath_gender <- db %>% 
      filter(Name == input$athlete_ui) %>% 
      pull(Gender) %>% 
      unique()
    
    res <- df_strength %>% 
      filter(Name == input$athlete_ui | (Name == "Squad Mean" & Gender == ath_gender)) %>%
      pivot_longer(cols = c(`Squat`, `Bench Pull`, `Deadlift`, `Bench Press`),
                   names_to = "Metric", values_to = "value") %>%
      mutate(Legend_Label = paste(Name, ifelse(is.na(Date), "", as.character(Date)), sep = "<br>"))
    
    res <- res %>%
      left_join(benchmark_lookup %>% filter(Gender == ath_gender), 
                by = c("Metric" = "Test")) 
    
    if (input$strength_metric_ui != "All") {
      res <- res %>% filter(Metric == input$strength_metric_ui)
    }
    
    res <- res %>% 
      mutate(Legend_Label = ifelse(Name == "Squad Mean", "Squad Mean",
                                   paste(Name, ifelse(is.na(Date), "", 
                                                         as.character(Date)), 
                                         sep = "<br>")))
    return(res)
  })
  
  
   ### Force Decks ###
   
  filtered_df_FDecks <- reactive({
    req(input$athlete_ui, input$FDecks_test_ui)
    
    ath_gender <- db %>% 
      filter(Name == input$athlete_ui) %>% 
      pull(Gender) %>% 
      unique()
    
    res <- df_FDecks %>% 
      filter(Name == input$athlete_ui | (Name == "Squad Mean" & Gender == ath_gender)) %>%
      mutate(Legend_Label = paste(Name, ifelse(is.na(Date), "", 
                                                  as.character(Date)), 
                                  Test_Type, sep = "<br>"))
    
    res <- res %>%
      left_join(benchmark_lookup %>% filter(Gender == ath_gender), 
                by = c("Metric" = "Test")) 
    
    if (input$FDecks_test_ui != "All") {
      res <- res %>% filter(Test_Type == input$FDecks_test_ui)
    }
    
    res <- res %>% 
      mutate(Legend_Label = ifelse(Name == "Squad Mean", "Squad Mean",
                                   paste(Name, ifelse(is.na(Date), "", 
                                                         as.character(Date)), 
                                         sep = "<br>")),
             Metric_Wrapped = gsub(" ", "<br>", Metric))
    return(res)
  })
  
  
  ## Output Plots ##
  
  output$spider <- renderPlotly({
    req(input$athlete_ui)
    
    test_order <- c("2000", "5000", "30minR20", "4mmol", "2mmol")
    selected_athlete <- input$athlete_ui
    
    most_recent_profile_raw <- db %>%
      filter(Name == selected_athlete) %>%
      group_by(Test) %>%
      slice_max(order_by = Date, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(Name, Gender, Date, Test, Name_Label, Power, Score, Time_or_Split) %>%
      mutate(Test = as.character(Test))
    
    best_profile_raw <- db %>%
      filter(Name == selected_athlete) %>%
      group_by(Test) %>%
      slice_max(order_by = Score, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(Name, Gender, Date, Test, Name_Label, Power, Score, Time_or_Split) %>%
      mutate(Test = as.character(Test))
    
    test_template <- tibble(Test = test_order)
    
    selected_gender <- db %>%
      filter(Name == selected_athlete) %>%
      slice(1) %>%
      pull(Gender)
    
    most_recent_profile <- test_template %>%
      left_join(most_recent_profile_raw, by = "Test") %>%
      mutate(
        Name = coalesce(Name, selected_athlete),
        Gender = coalesce(Gender, selected_gender),
        Score = coalesce(Score, 0),
        Power = coalesce(Power, 0),
        Time_or_Split = ifelse(is.na(Time_or_Split), "No data", as.character(Time_or_Split)),
        Test = factor(Test, levels = test_order)
      ) %>%
      arrange(Test)
    
    best_profile <- test_template %>%
      left_join(best_profile_raw, by = "Test") %>%
      mutate(
        Name = coalesce(Name, selected_athlete),
        Gender = coalesce(Gender, selected_gender),
        Score = coalesce(Score, 0),
        Power = coalesce(Power, 0),
        Time_or_Split = ifelse(is.na(Time_or_Split), "No data", as.character(Time_or_Split)),
        Test = factor(Test, levels = test_order)
      ) %>%
      arrange(Test)
    
    benchmark_gender <- benchmark_lookup %>%
      filter(Gender == selected_gender) %>%
      mutate(Test = factor(Test, levels = test_order)) %>%
      arrange(Test)
    
    junior_benchmark <- benchmark_gender %>% filter(Tier == "Junior") %>% arrange(Test)
    u21_benchmark <- benchmark_gender %>% filter(Tier == "U21") %>% arrange(Test)
    u23_benchmark <- benchmark_gender %>% filter(Tier == "U23") %>% arrange(Test)
    senior_benchmark <- benchmark_gender %>% filter(Tier == "Senior") %>% arrange(Test)
    
    most_recent_vals <- most_recent_profile %>% arrange(Test) %>% pull(Score)
    most_recent_power <- most_recent_profile %>% arrange(Test) %>% pull(Power)
    most_recent_time <- most_recent_profile %>% arrange(Test) %>% pull(Time_or_Split)
    most_recent_date <- most_recent_profile %>% arrange(Test) %>% pull(Date)
    
    best_vals <- best_profile %>% arrange(Test) %>% pull(Score)
    best_power <- best_profile %>% arrange(Test) %>% pull(Power)
    best_time <- best_profile %>% arrange(Test) %>% pull(Time_or_Split)
    best_date <- best_profile %>% arrange(Test) %>% pull(Date)
    
    theta_vals <- c(test_order, test_order[1])
    
    most_recent_vals  <- c(most_recent_vals, most_recent_vals[1])
    most_recent_power <- c(most_recent_power, most_recent_power[1])
    most_recent_time  <- c(most_recent_time, most_recent_time[1])
    most_recent_date  <- c(most_recent_date, most_recent_date[1])
    
    best_vals  <- c(best_vals, best_vals[1])
    best_power <- c(best_power, best_power[1])
    best_time  <- c(best_time, best_time[1])
    best_date  <- c(best_date, best_date[1])
    
    junior_vals <- rep(25, length(theta_vals))
    u21_vals    <- rep(50, length(theta_vals))
    u23_vals    <- rep(75, length(theta_vals))
    senior_vals <- rep(100, length(theta_vals))
    
    junior_power <- c(junior_benchmark$Power, junior_benchmark$Power[1])
    u21_power    <- c(u21_benchmark$Power, u21_benchmark$Power[1])
    u23_power    <- c(u23_benchmark$Power, u23_benchmark$Power[1])
    senior_power <- c(senior_benchmark$Power, senior_benchmark$Power[1])
    
    junior_time <- c(junior_benchmark$Time_or_Split, junior_benchmark$Time_or_Split[1])
    u21_time    <- c(u21_benchmark$Time_or_Split, u21_benchmark$Time_or_Split[1])
    u23_time    <- c(u23_benchmark$Time_or_Split, u23_benchmark$Time_or_Split[1])
    senior_time <- c(senior_benchmark$Time_or_Split, senior_benchmark$Time_or_Split[1])
    
    most_recent_date_label <- ifelse(is.na(most_recent_date), "No data", format(most_recent_date, "%d/%m/%Y"))
    best_date_label <- ifelse(is.na(best_date), "No data", format(best_date, "%d/%m/%Y"))
    
    most_recent_hover <- paste0(
      "<b>", theta_vals, "</b><br>",
      "Score: ", most_recent_vals, "<br>",
      "Power: ", round(most_recent_power, 0), " W<br>",
      "Time/Split: ", format_split(most_recent_time), "<br>",
      "Date: ", most_recent_date_label
    )
    
    best_hover <- paste0(
      "<b>", theta_vals, "</b><br>",
      "Score: ", best_vals, "<br>",
      "Power: ", round(best_power, 0), " W<br>",
      "Time/Split: ", format_split(best_time), "<br>",
      "Date: ", best_date_label
    )
    
    junior_hover <- paste0("<b>", theta_vals, "</b><br>Score: 25<br>Power: ", round(junior_power,0), " W<br>", "Time/Split: ", junior_time)
    u21_hover    <- paste0("<b>", theta_vals, "</b><br>Score: 50<br>Power: ", round(u21_power,0), " W<br>", "Time/Split: ", u21_time)
    u23_hover    <- paste0("<b>", theta_vals, "</b><br>Score: 75<br>Power: ", round(u23_power,0), " W<br>", "Time/Split: ", u23_time)
    senior_hover <- paste0("<b>", theta_vals, "</b><br>Score: 100<br>Power: ", round(senior_power,0), " W<br>", "Time/Split: ", senior_time)
    
    junior_col <- "#BDBDBD"; u21_col <- "#CD7F32"; u23_col <- "#2E8B57"; senior_col <- "#D4AF37"
    recent_col <- "#1F4E79"; best_col <- "#C00000"
    
    
    plot_ly() %>%
      add_trace(type = "scatterpolar", mode = "lines",
                r = junior_vals, theta = theta_vals, text = junior_hover,
                hovertemplate = "%{text}<extra>Junior</extra>", name = "Junior",
                line = list(color = junior_col, width = 2, dash = "solid")) %>%
      add_trace(type = "scatterpolar", mode = "lines",
                r = u21_vals, theta = theta_vals, text = u21_hover,
                hovertemplate = "%{text}<extra>U21</extra>", name = "U21",
                line = list(color = u21_col, width = 2, dash = "solid")) %>%
      add_trace(type = "scatterpolar", mode = "lines",
                r = u23_vals, theta = theta_vals, text = u23_hover,
                hovertemplate = "%{text}<extra>U23</extra>", name = "U23",
                line = list(color = u23_col, width = 2, dash = "solid")) %>%
      add_trace(type = "scatterpolar", mode = "lines",
                r = senior_vals, theta = theta_vals, text = senior_hover,
                hovertemplate = "%{text}<extra>Senior</extra>", name = "Senior",
                line = list(color = senior_col, width = 2, dash = "solid")) %>%
      add_trace(type = "scatterpolar", mode = "lines+markers",
                r = most_recent_vals, theta = theta_vals, text = most_recent_hover,
                hovertemplate = paste0("%{text}<extra>", " Most Recent</extra>"),
                name = paste("Most Recent"), fill = "toself",
                fillcolor = "rgba(31,78,121,0.20)", 
                line = list(color = recent_col, width = 3),
                marker = list(size = 8, color = recent_col)) %>%
      add_trace(type = "scatterpolar", mode = "lines+markers",
                r = best_vals, theta = theta_vals, text = best_hover,
                hovertemplate = paste0("%{text}<extra>", " Best</extra>"),
                name = paste("Best"), fill = "none",
                line = list(color = best_col, width = 3),
                marker = list(size = 8, color = best_col)) %>%
      layout(font = list(color = "black"),
             legend = list(font = list(color = "black")),
             showlegend = TRUE,
             polar = list(
               bgcolor = "white",
               radialaxis = list(visible = TRUE, range = c(0,100),
                                 tickvals = c(25,50,75,100),
                                 ticktext = c("Junior","U21","U23","Senior"),
                                 tickfont = list(color = "black"),
                                 showline = TRUE, 
                                 showgrid = FALSE, 
                                 linecolor = "black"),
               angularaxis = list(type = "category",
                                  tickfont = list(color = "black"),
                                  showline = TRUE, 
                                  showgrid = TRUE, 
                                  linecolor = "black")))
    
  })
  
  output$trunk_plot_left <- renderPlotly({
    req(filtered_df_trunk())
    
    data <- filtered_df_trunk() %>% 
      dplyr::filter(Metric %in% c("Prone Endurance","Supine Endurance"))
    
    # Get benchmark values for the background band
    o_low <- na.omit(data$OrangeLow)[1]
    o_high <- na.omit(data$OrangeHigh)[1]
    
    all_labels <- unique(data$Legend_Label)
    athlete_labels <- all_labels[all_labels != "Squad Mean"]
    
    ath_colors <- colorRampPalette(c("#0073b7", "#66b3ff"))(length(athlete_labels))
    
    pal <- c(ath_colors, "#999999")
    names(pal) <- c(athlete_labels, "Squad Mean")
    
    plot_ly(data) %>%
      add_bars(x = ~Metric_Wrapped, 
               y = ~value, 
               color = ~Legend_Label,
               colors = pal) %>% 
      layout(
        margin = list(l = 20, r = 20, b = 20, t = 10, pad = 3),
        hovermode = "closest", 
        hoverlabel = list(bgcolor = "white", font = list(size = 12)),
        yaxis = list(tickangle = 0, automargin = TRUE, title = "Seconds"),
        xaxis = list(title = "", type = "category"),
        barmode = 'group',
        legend = list(orientation = "h",
                      xanchor = "center", 
                      x = 0.5,  
                      y = 1.1,  
                      yanchor = "bottom"
        ),
        shapes = list(
          list(type = "rect", layer = "below",
               fillcolor = "rgba(0, 255, 0, 0.2)", # Green
               line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper",
               y0 = o_high, y1 = 200), 
          list(type = "rect", layer = "below",
               fillcolor = "rgba(255, 165, 0, 0.2)", # Orange
               line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper",
               y0 = o_low, y1 = o_high), 
          list(type = "rect", layer = "below",
               fillcolor = "rgba(255, 0, 0, 0.2)", # Red
               line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper",
               y0 = 0, y1 = o_low) 
        )) %>% config(displayModeBar = FALSE)
    
  })
  
  output$trunk_plot_right <- renderPlotly({
    req(filtered_df_trunk())
    
    data <- filtered_df_trunk() %>% 
      dplyr::filter(Metric %in% c("Left Side Hold","Right Side Hold"))
    
    o_low <- na.omit(data$OrangeLow)[1]
    o_high <- na.omit(data$OrangeHigh)[1]
    
    all_labels <- unique(data$Legend_Label)
    athlete_labels <- all_labels[all_labels != "Squad Mean"]
    
    ath_colors <- colorRampPalette(c("#0073b7", "#66b3ff"))(length(athlete_labels))
    
    pal <- c(ath_colors, "#999999")
    names(pal) <- c(athlete_labels, "Squad Mean")
    
    plot_ly(data) %>%
      add_bars(x = ~Metric_Wrapped, 
               y = ~value, 
               color = ~Legend_Label,
               colors = pal) %>% 
      layout(
        margin = list(l = 20, r = 20, b = 20, t = 10, pad = 3),
        yaxis = list(title = "Seconds"),
        xaxis = list(tickangle = 0, automargin = TRUE, title = "", type = "category"),
        barmode = 'group',
        legend = list(orientation = "h",   # Horizontal legend
                      xanchor = "center",  # Anchor point for horizontal alignment
                      x = 0.5,             # Center it (0 is left, 1 is right)
                      y = 1.1,             # Position above plot (1 is top edge)
                      yanchor = "bottom"   # Anchor point for vertical alignment
        ),
        shapes = list(
          list(type = "rect", layer = "below",
               fillcolor = "rgba(0, 255, 0, 0.2)", # Green
               line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper",
               y0 = o_high, y1 = 150), 
          list(type = "rect", layer = "below",
               fillcolor = "rgba(255, 165, 0, 0.2)", # Orange
               line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper",
               y0 = o_low, y1 = o_high), 
          list(type = "rect", layer = "below",
               fillcolor = "rgba(255, 0, 0, 0.2)", # Red
               line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper",
               y0 = 0, y1 = o_low) 
        )
      ) %>% config(displayModeBar = FALSE) 
    
  })
  
  output$MSK_plot <- renderPlotly({
    data <- filtered_df_MSK()
    req(nrow(data) > 0)
    
    # Get benchmark values safely now that we know data exists
    tmp_low <- na.omit(data$OrangeLow)
    tmp_high <- na.omit(data$OrangeHigh)
    
    # Handle fallback if benchmarks themselves are missing in lookup table
    o_low  <- if (length(tmp_low)  > 0) as.numeric(tmp_low[1])  else 0
    o_high <- if (length(tmp_high) > 0) as.numeric(tmp_high[1]) else 100
    
    all_labels <- unique(as.character(data$Legend_Label))
    athlete_labels <- setdiff(all_labels, "Squad Mean")
    ath_colors <- if (length(athlete_labels) > 0) colorRampPalette(c("#0073b7","#66b3ff"))(length(athlete_labels)) else character(0)
    
    pal <- c(ath_colors, "#999999")
    names(pal) <- c(athlete_labels, "Squad Mean")
    
    pal_vec <- pal[all_labels]
    pal_vec[is.na(pal_vec)] <- "#999999"
    buffer <- 10
    min_y <- min(c((data$value - buffer), (o_low - buffer)), na.rm = TRUE)
    max_y <- max(c((data$value + buffer), (o_high + buffer)), na.rm = TRUE)
    
    plot_ly(data) %>%
      add_bars(x = ~Metric_Wrapped, 
               y = ~value, 
               color = ~Legend_Label,
               colors = pal) %>% 
      layout(
        yaxis = list(title = "Score", range=c(min_y,max_y)),
        xaxis = list(tickangle = 0, automargin = TRUE, title = "", type = "category"),
        barmode = 'group',
        legend = list(orientation = "v"),
        shapes = if (input$MSK_metric_ui == "All") list() else list(
          list(type = "rect", layer = "below", fillcolor = "rgba(0,255,0,0.2)", line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper", yref = "y", y0 = o_high, y1 = max_y),
          list(type = "rect", layer = "below", fillcolor = "rgba(255,165,0,0.2)", line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper", yref = "y", y0 = o_low, y1 = o_high),
          list(type = "rect", layer = "below", fillcolor = "rgba(255,0,0,0.2)", line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper", yref = "y", y0 = min_y, y1 = o_low)
        )
      )
  })
  
  output$strength_plot <- renderPlotly({
    data <- filtered_df_strength()
    req(nrow(data) > 0)
    
    # Get benchmark values safely now that we know data exists
    tmp_low <- na.omit(data$OrangeLow)
    tmp_high <- na.omit(data$OrangeHigh)
    
    # Handle fallback if benchmarks themselves are missing in lookup table
    o_low  <- if (length(tmp_low)  > 0) as.numeric(tmp_low[1])  else 0
    o_high <- if (length(tmp_high) > 0) as.numeric(tmp_high[1]) else 100
    
    all_labels <- unique(data$Legend_Label)
    athlete_labels <- all_labels[all_labels != "Squad Mean"]
    ath_colors <- if (length(athlete_labels) > 0) colorRampPalette(c("#0073b7","#66b3ff"))(length(athlete_labels)) else character(0)
    
    pal <- c(ath_colors, "#999999")
    names(pal) <- c(athlete_labels, "Squad Mean")
    
    pal_vec <- pal[all_labels]
    pal_vec[is.na(pal_vec)] <- "#999999"
    buffer <- 10
    min_y <- min(c((data$value - buffer), (o_low - buffer)), na.rm = TRUE)
    max_y <- max(c((data$value + buffer), (o_high + buffer)), na.rm = TRUE)
    
    plot_ly(data) %>%
      add_bars(x = ~Metric, 
               y = ~value, 
               color = ~Legend_Label,
               colors = pal) %>% 
      layout(
        yaxis = list(title = "Load (kg)", range=c(min_y,max_y)),
        xaxis = list(title = "", type = "category"),
        barmode = 'group',
        legend = list(orientation = "v"),
        shapes = if (input$strength_metric_ui == "All") list() else list(
          list(type = "rect", layer = "below", fillcolor = "rgba(0,255,0,0.2)", line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper", yref = "y", y0 = o_high, y1 = max_y),
          list(type = "rect", layer = "below", fillcolor = "rgba(255,165,0,0.2)", line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper", yref = "y", y0 = o_low, y1 = o_high),
          list(type = "rect", layer = "below", fillcolor = "rgba(255,0,0,0.2)", line = list(width = 0),
               x0 = 0, x1 = 1, xref = "paper", yref = "y", y0 = min_y, y1 = o_low)
        )
      )
  })
  
  output$FDecks_plot_left <- renderPlotly({
    data <- filtered_df_FDecks() %>% 
      filter(Metric %in% c("Concentric Mean Force", "Concentric Peak Force")) %>%
      group_by(Legend_Label,Metric_Wrapped) %>%
      summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE)))
      
    req(nrow(data) > 0)
    
    # Get benchmark values safely now that we know data exists
    tmp_low <- na.omit(data$OrangeLow)
    tmp_high <- na.omit(data$OrangeHigh)
    
    # Handle fallback if benchmarks themselves are missing in lookup table
    o_low  <- if (length(tmp_low)  > 0) as.numeric(tmp_low[1])  else 0
    o_high <- if (length(tmp_high) > 0) as.numeric(tmp_high[1]) else 100
    
    all_labels <- unique(data$Legend_Label)
    athlete_labels <- all_labels[all_labels != "Squad Mean"]
    ath_colors <- if (length(athlete_labels) > 0) colorRampPalette(c("#0073b7","#66b3ff"))(length(athlete_labels)) else character(0)
    
    pal <- c(ath_colors, "#999999")
    names(pal) <- c(athlete_labels, "Squad Mean")
    
    buffer <- 10
    min_y <- min(c((data$Value - buffer), (o_low - buffer)), na.rm = TRUE)
    max_y <- max(c((data$Value + buffer), (o_high + buffer)), na.rm = TRUE)
    
    plot_ly(data) %>%
      add_bars(x = ~Metric_Wrapped, 
               y = ~Value, 
               color = ~Legend_Label,
               colors = pal) %>% 
      layout(
        yaxis = list(title = "units [N]",range = c(min_y,max_y)),
        xaxis = list(title = "", type = "category"),
        barmode = 'group',
        legend = list(orientation = "v",
                      font = list(size=10))
      )
  })
  
  output$FDecks_plot_mid <- renderPlotly({
    data <- filtered_df_FDecks() %>% 
      filter(Metric %in% c("Eccentric Deceleration Impulse","Concentric Impulse")) %>%
      group_by(Legend_Label,Metric_Wrapped) %>%
      summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE)))
    
    req(nrow(data) > 0)
    
    # Get benchmark values safely now that we know data exists
    tmp_low <- na.omit(data$OrangeLow)
    tmp_high <- na.omit(data$OrangeHigh)
    
    # Handle fallback if benchmarks themselves are missing in lookup table
    o_low  <- if (length(tmp_low)  > 0) as.numeric(tmp_low[1])  else 0
    o_high <- if (length(tmp_high) > 0) as.numeric(tmp_high[1]) else 100
    
    all_labels <- unique(data$Legend_Label)
    athlete_labels <- all_labels[all_labels != "Squad Mean"]
    ath_colors <- if (length(athlete_labels) > 0) colorRampPalette(c("#0073b7","#66b3ff"))(length(athlete_labels)) else character(0)
    
    pal <- c(ath_colors, "#999999")
    names(pal) <- c(athlete_labels, "Squad Mean")
    
    buffer <- 10
    min_y <- min(c((data$Value - buffer), (o_low - buffer)), na.rm = TRUE)
    max_y <- max(c((data$Value + buffer), (o_high + buffer)), na.rm = TRUE)
    
    plot_ly(data) %>%
      add_bars(x = ~Metric_Wrapped, 
               y = ~Value, 
               color = ~Legend_Label,
               colors = pal) %>% 
      layout(
        yaxis = list(title = "Impulse [Ns]",range = c(min_y,max_y)),
        xaxis = list(title = "", type = "category"),
        barmode = 'group',
        legend = list(orientation = "v",
                      font = list(size=10))
      )
  })
  
  output$FDecks_plot_right <- renderPlotly({
    data <- filtered_df_FDecks() %>% 
      filter(Metric == "Max Jump Height (Flight Time)") %>%
      group_by(Legend_Label,Metric_Wrapped) %>%
      summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE)))
      
    req(nrow(data) > 0)
    
    # Get benchmark values safely now that we know data exists
    tmp_low <- na.omit(data$OrangeLow)
    tmp_high <- na.omit(data$OrangeHigh)
    
    # Handle fallback if benchmarks themselves are missing in lookup table
    o_low  <- if (length(tmp_low)  > 0) as.numeric(tmp_low[1])  else 0
    o_high <- if (length(tmp_high) > 0) as.numeric(tmp_high[1]) else 100
    
    all_labels <- unique(data$Legend_Label)
    athlete_labels <- all_labels[all_labels != "Squad Mean"]
    ath_colors <- if (length(athlete_labels) > 0) colorRampPalette(c("#0073b7","#66b3ff"))(length(athlete_labels)) else character(0)
    
    pal <- c(ath_colors, "#999999")
    names(pal) <- c(athlete_labels, "Squad Mean")
    
    buffer <- 10
    min_y <- min(c((data$Value - buffer), (o_low - buffer)), na.rm = TRUE)
    max_y <- max(c((data$Value + buffer), (o_high + buffer)), na.rm = TRUE)
    
    plot_ly(data) %>%
      add_bars(x = ~Metric_Wrapped, 
               y = ~Value, 
               color = ~Legend_Label,
               colors = pal) %>% 
      layout(
        yaxis = list(title = "Height [cm]", range = c(min_y,max_y)),
        xaxis = list(title = "", type = "category"),
        barmode = 'group',
        legend = list(orientation = "v",
                      font = list(size=10))
      )
  })
  
}

# Run the application
shinyApp(ui = ui, server = server)

