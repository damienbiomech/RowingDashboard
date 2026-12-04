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
print(Club_list)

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

df_trunk <- AMS_Trunk %>% rename(name = about) %>% 
  mutate(date = as.Date(start_date, format = "%d/%m/%Y")) %>% 
  select(date, name,`Prone Hold (Biering-Sorensen Test)`,`Supine Endurance`,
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
                          unit = c("ÃÂ°","ÃÂ°",
                                   "ÃÂ°",
                                   "ÃÂ°","ÃÂ°",
                                   "ÃÂ°","ÃÂ°",
                                   "ÃÂ°",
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
                     img(src="nswis_logo.jpg", width = "100%"),
                     selectizeInput("club_ui", label = "Club", choices = ""),
                     hr(),
                     selectizeInput("athlete_ui", label="Athlete", choices="")
                   ),
                   div(style = "padding: 10px 15px 6px 15px;",
                       downloadButton("download_report_card", "Download Report Card", 
                                      class = "btn-success", 
                                      style = "width: 100%; color: #fff; font-weight: 600; white-space: normal;")),
                   div(style = "padding: 4px 15px 10px 15px;",
                       tags$button(
                         id = "print_page_btn",
                         type = "button",
                         class = "btn btn-default",
                         onclick = "window.nswisPrintPage();",
                         style = "width: 100%; font-weight: 600; color: #001550; background-color: #f8fafc; border-color: #cbd5e1;",
                         icon("print"), " Print Current Page"
                       ))
  ),
  dashboardBody(
    tags$head(
      includeCSS("assets/report_dashboard.css"),
      tags$script(HTML("
        (function() {
          function resizePlotsForPrint() {
            var plots = document.querySelectorAll('.tab-pane.active .js-plotly-plot');
            var tasks = [];
            plots.forEach(function(el) {
              if (window.Plotly && el.data) {
                el.dataset.prevWidth = el.style.width || '';
                tasks.push(Plotly.relayout(el, { autosize: false, width: 670 }));
              }
            });
            return Promise.all(tasks);
          }
          function restorePlotsAfterPrint() {
            var plots = document.querySelectorAll('.js-plotly-plot');
            plots.forEach(function(el) {
              if (window.Plotly && el.data) {
                el.style.width = el.dataset.prevWidth || '100%';
                Plotly.relayout(el, { autosize: true, width: null }).then(function() {
                  Plotly.Plots.resize(el);
                });
              }
            });
          }
          window.addEventListener('beforeprint', resizePlotsForPrint);
          window.addEventListener('afterprint', restorePlotsAfterPrint);
          window.nswisPrintPage = function() {
            resizePlotsForPrint().then(function() {
              setTimeout(function() { window.print(); }, 120);
            }).catch(function() {
              window.print();
            });
          };
        })();
      "))
    ),
    uiOutput("print_header_ui"),
    tabsetPanel(
      tabPanel("Domestic Racing",
               div(style = "padding: 10px 0;",
                   div(class = "no-print",
                       fluidRow(
                         column(width = 3,
                                selectizeInput("domestic_boat_class_ui", label = "Boat Class", 
                                               choices = c("All"), selected = "All", width = "100%")),
                         column(width = 3,
                                selectizeInput("domestic_age_cat_ui", label = "Benchmark Standard",
                                               choices = c("Open / SNR", "U23", "U19"),
                                               selected = "Open / SNR", width = "100%"))
                       )),
                   div(class = "print-break-after",
                       fluidRow(
                         column(width = 12,
                                box(title = "Performance Context vs. Event Benchmarks (Avg Gold Medal & A-Finalist)",
                                    status = "primary", solidHeader = TRUE, collapsible = TRUE, width = 12,
                                    plotlyOutput("domestic_racing_plot", height = "420px")))
                       )),
                   div(class = "print-break-after",
                       uiOutput("domestic_racing_dashboard_ui")),
                   comments_panel_ui("comments_race", "Domestic Racing"))
      ),
      tabPanel("Physiology",
               div(style = "padding: 10px 0;",
                   uiOutput("physiology_cards_ui"),
                   div(class = "print-break-after",
                       fluidRow(
                         column(width = 6,
                                box(title = "Physiological Profile (Radar)", status = "primary",
                                    solidHeader = TRUE, collapsible = TRUE, width = 12,
                                    plotlyOutput("spider", height = "440px"))),
                         column(width = 6,
                                box(title = "Testing Results", status = "primary",
                                    solidHeader = TRUE, collapsible = TRUE, width = 12,
                                    div(style = "min-height: 440px; overflow-x: auto;",
                                        uiOutput("physiology_table_ui"))))
                       )),
                   comments_panel_ui("comments_physiology", "Physiology"))
      ),
      tabPanel("Technical",
               h4(),
               div(class = "no-print",
                   fluidRow(
                     column(width = 4,
                            selectizeInput("set.Boat", label = "Boat Class", choices = NULL, width = "100%")),
                     column(width = 5,
                            selectizeInput("set.Rate", label = "Stroke Rate",
                                           choices = c("All Rates", "20", "20-24", "24-28", "28-32", "32-36", "36-40", ">40"),
                                           selected = "All Rates", multiple = TRUE,
                                           options = list(plugins = list("remove_button")), width = "100%")),
                     column(width = 3,
                            tags$div(style = "margin-top: 25px;",
                                     checkboxInput("set.Only2km", label = "2km Pieces (â¥28 spm)", value = FALSE)))
                   )),
               uiOutput("SummaryCards"),
               uiOutput("SummaryArchetype"),
               div(class = "print-break-after",
                   fluidRow(
                     column(width = 6,
                            box(title = "Biomechanical Fingerprint (Radar)", status = "success", 
                                solidHeader = TRUE, collapsible = TRUE, width = 12,
                                plotlyOutput("SummaryRadar", height = 440))),
                     column(width = 6,
                            box(title = "Core Capabilities & Stroke Profile", status = "success", 
                                solidHeader = TRUE, collapsible = TRUE, width = 12,
                                plotOutput("SummaryPanels", height = 440)))
                   )),
               div(class = "print-break-after",
                   fluidRow(
                     column(width = 12,
                            box(title = "Boat-Class Power vs. Speed Efficiency Map (Drive vs. Boat Run)", status = "primary",
                                solidHeader = TRUE, collapsible = TRUE, width = 12,
                                plotlyOutput("SummaryEfficiencyMap", height = 360)))
                   )),
               div(class = "print-break-after",
                   fluidRow(
                     column(width = 12,
                            box(title = "Metric Glossary & Benchmark References", status = "info", 
                                solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE, width = 12,
                                uiOutput("SummaryContext")))
                   )),
               comments_panel_ui("comments_biomechanics", "Technical")
      ),
      tabPanel("MSK",
               div(style = "padding: 10px 0;",
                   div(class = "print-break-after",
                       uiOutput("msk_dashboard_ui")),
                   comments_panel_ui("comments_msk", "Musculoskeletal Screening"))
      ),
      tabPanel("Trunk",
               div(style = "padding: 10px 0;",
                   div(class = "print-break-after",
                       uiOutput("trunk_dashboard_ui")),
                   comments_panel_ui("comments_trunk", "Trunk Capacity"))
      ),
      tabPanel("Strength",
               div(style = "padding: 10px 0;",
                   div(class = "print-break-after",
                       uiOutput("strength_dashboard_ui")),
                   comments_panel_ui("comments_strength", "Strength"))
      ),
      tabPanel("Jumps",
               div(style = "padding: 10px 0;",
                   div(class = "print-break-after",
                       uiOutput("jumps_dashboard_ui")),
                   comments_panel_ui("comments_jumps", "Jumps / ForceDecks"))
      )
    )
  )
)

##############################################################################

### Server ###
server <- function(input, output, session) {
  
  output$print_header_ui <- renderUI({
    ath <- input$athlete_ui %||% ""
    club_lbl <- ""
    if (nzchar(ath) && exists("Club_list")) {
      m <- Club_list[tolower(trimws(Club_list$name)) == tolower(trimws(ath)), , drop = FALSE]
      if (nrow(m) > 0 && !is.na(m$club[1])) club_lbl <- paste0(" Â· ", as.character(m$club[1]))
    }
    div(
      class = "print-only-header",
      div(style = "font-size:18px; font-weight:800; color:#001550;",
          paste0("NSWIS Rowing Dashboard", if (nzchar(ath)) paste0(" â ", ath, club_lbl) else "")),
      div(style = "font-size:11px; color:#5B6478;",
          paste0("Printed ", format(Sys.Date(), "%d %b %Y")))
    )
  })
  
  comments_rv <- reactiveVal(load_practitioner_comments())
  selected_athlete_r <- reactive(input$athlete_ui)
  
  comments_panel_server("comments_physiology",   "physiology",            selected_athlete_r, Athlete_ID, comments_rv)
  comments_panel_server("comments_biomechanics", "biomechanics",          selected_athlete_r, Athlete_ID, comments_rv)
  comments_panel_server("comments_msk",          "msk",                   selected_athlete_r, Athlete_ID, comments_rv)
  comments_panel_server("comments_trunk",        "trunk",                 selected_athlete_r, Athlete_ID, comments_rv)
  comments_panel_server("comments_strength",     "strength_conditioning", selected_athlete_r, Athlete_ID, comments_rv)
  comments_panel_server("comments_jumps",        "jumps",                 selected_athlete_r, Athlete_ID, comments_rv)
  comments_panel_server("comments_race",         "race",                  selected_athlete_r, Athlete_ID, comments_rv)
  
  clubs <- c("all", sort(unique(db$club)))
  updateSelectizeInput(session, "club_ui", choices = clubs, server = TRUE)
  
  format_split <- function(x) {
    ifelse(is.na(x) | x == "No data","No data",sub("^0","", sub("^.* ","",x)))
  }
  
  filtered_db <- reactive({
    req(input$club_ui)
    if (input$club_ui == "all") db else db %>% dplyr::filter(club == input$club_ui)
  })
  
  observe({
    req(filtered_db())
    athlete_choices <- sort(unique(filtered_db()$name))
    updateSelectizeInput(session, "athlete_ui", 
                         choices = athlete_choices, server = TRUE)
  })
  
  # Download Handler for NSWIS Report Card (renders from in-memory data)
  output$download_report_card <- downloadHandler(
    filename = function() {
      slug <- gsub("[^A-Za-z0-9]+", "_", input$athlete_ui %||% "athlete")
      paste0("NSWIS_Report_Card_", slug, ".html")
    },
    content = function(file) {
      req(input$athlete_ui)
      
      ath_row <- Athlete_ID %>% dplyr::filter(name == input$athlete_ui)
      if (nrow(ath_row) == 0) ath_row <- Club_list %>% dplyr::filter(name == input$athlete_ui)
      ath_id <- as.character(ath_row$athlete_id[1])
      
      rc_dir <- "data"
      rd_file <- function(f) {
        p <- file.path(rc_dir, f)
        if (file.exists(p)) readr::read_csv(p, show_col_types = FALSE, locale = readr::locale(encoding = "UTF-8"), na = c("", "NA")) else NULL
      }
      
      # Build live biomechanics data for the athlete from SQLite DB
      ath_bio <- build_athlete_biomech_report_data(
        ath_name = input$athlete_ui,
        ath_id   = ath_id,
        md       = Bio_MetaData,
        db_path  = get_biomech_db_path()
      )
      
      bio_dataset <- if (!is.null(ath_bio$biomech) && nrow(ath_bio$biomech) > 0) ath_bio$biomech else NULL
      fc_dataset  <- if (!is.null(ath_bio$force_curve) && nrow(ath_bio$force_curve) > 0) ath_bio$force_curve else NULL
      
      in_mem_data <- list(
        athletes    = Athletes_master,
        benchmarks  = report_benchmarks,
        msk         = if (!is.null(MSK_csv)) MSK_csv %>% mutate(athlete_id = as.character(athlete_id)) else NULL,
        trunk       = if (!is.null(trunk_csv)) trunk_csv %>% mutate(athlete_id = as.character(athlete_id)) else NULL,
        sandc       = if (!is.null(strength_test)) strength_test %>% mutate(athlete_id = as.character(athlete_id)) else NULL,
        physiology  = if (!is.null(physiology_csv)) physiology_csv %>% mutate(athlete_id = as.character(athlete_id)) else NULL,
        lactate     = if (!is.null(lactate_csv)) lactate_csv %>% mutate(athlete_id = as.character(athlete_id)) else NULL,
        biomech     = bio_dataset,
        force_curve = fc_dataset,
        races       = domestic_races_db,
        gms         = rd_file("gms.csv"),
        comments    = comments_rv()
      )
      
      if (!rmarkdown::pandoc_available()) {
        p_quarto <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
        if (dir.exists(p_quarto)) Sys.setenv(RSTUDIO_PANDOC = p_quarto)
      }
      
      rmarkdown::render(
        input = "NSWIS_Report_Card.Rmd",
        output_file = file,
        params = list(
          athlete_id = ath_id,
          data_sources = in_mem_data
        ),
        envir = new.env(parent = globalenv()),
        quiet = TRUE
      )
    }
  )
  
  
  ### On-Water (Profile Tab) ###
  
  # Filter Biomechanics MetaData by Athlete Name
  Athlete_ids <- reactive({
    req(input$athlete_ui)
    Bio_MetaData %>% dplyr::filter(Name == input$athlete_ui)
  })
  
  observe({
    raw_ath_boats <- unique(Athlete_ids()$BoatClass)
    ath_choices <- sort(intersect(raw_ath_boats, CANONICAL_BOAT_CLASSES))
    if (length(ath_choices) == 0) ath_choices <- sort(raw_ath_boats[nzchar(raw_ath_boats) & !is.na(raw_ath_boats)])
    cur_boat <- isolate(input$set.Boat)
    sel_boat <- if (length(ath_choices) > 0) {
      if (!is.null(cur_boat) && cur_boat %in% ath_choices) cur_boat else ath_choices[1]
    } else character(0)
    updateSelectizeInput(session, "set.Boat", choices = ath_choices, selected = sel_boat)
  })
  
  Athlete_boat_ids <- reactive({
    req(input$set.Boat)
    Athlete_ids() %>% dplyr::filter(BoatClass == input$set.Boat)
  })
  
  # Track previous rate selection to enforce mutual exclusivity without loops
  prev_rate_selection <- reactiveVal("All Rates")
  
  observeEvent(Athlete_boat_ids(), {
    req(Athlete_boat_ids())
    avail_rates <- sort(unique(Athlete_boat_ids()$Rate.Bin))
    avail_rates <- avail_rates[nzchar(avail_rates) & !is.na(avail_rates)]
    rate_choices <- c("All Rates", avail_rates)
    
    current_sel <- isolate(input$set.Rate)
    if (is.null(current_sel) || length(current_sel) == 0) {
      sel <- "All Rates"
    } else {
      sel <- current_sel[current_sel %in% rate_choices]
      if (length(sel) == 0) sel <- "All Rates"
    }
    
    prev_rate_selection(sel)
    updateSelectizeInput(session, "set.Rate", choices = rate_choices, selected = sel)
  }, ignoreInit = FALSE)
  
  observeEvent(input$set.Rate, {
    new_input <- input$set.Rate
    current_prev <- prev_rate_selection()
    
    if (is.null(new_input) || length(new_input) == 0 || all(!nzchar(new_input))) {
      new_sel <- "All Rates"
    } else if ("All Rates" %in% new_input && length(new_input) > 1) {
      if ("All Rates" %in% current_prev) {
        new_sel <- setdiff(new_input, "All Rates")
      } else {
        new_sel <- "All Rates"
      }
    } else {
      new_sel <- new_input
    }
    
    if (!identical(sort(new_input), sort(new_sel))) {
      prev_rate_selection(new_sel)
      updateSelectizeInput(session, "set.Rate", selected = new_sel)
    } else {
      prev_rate_selection(new_sel)
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  FilteredId <- reactive({
    req(input$set.Rate, Athlete_boat_ids())
    data <- Athlete_boat_ids()
    
    if (!"All Rates" %in% input$set.Rate) {
      data <- data %>% dplyr::filter(Rate.Bin %in% input$set.Rate)
    }
    if (isTRUE(input$set.Only2km)) {
      dist_num <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(data$Distance))))
      rate_num <- suppressWarnings(as.numeric(data$Rating))
      data <- data[!is.na(dist_num) & dist_num >= 1750 & dist_num <= 2250 &
                   !is.na(rate_num) & rate_num >= 28, , drop = FALSE]
    }
    data
  })
  
  # Filter SBS Data by Boat Class (keeps all rate benchmarks for boat class)
  filtered_SBS <- reactive({
    req(input$set.Boat)
    SBS_ave %>% dplyr::filter(BoatClass == input$set.Boat)
  })
  
  active_rate_bins <- reactive({
    req(FilteredId())
    bins <- sort(unique(FilteredId()$Rate.Bin))
    bins[nzchar(bins) & !is.na(bins)]
  })
  
  df_TS <- reactive({
    req(input$athlete_ui, FilteredId()$SessionId)
    fetch_ts_raw(FilteredId(), input$athlete_ui)
  })
  
  filtered_SBS_athlete <- reactive({
    req(input$athlete_ui, input$set.Boat, FilteredId()$SessionId)
    data <- fetch_aperiodic_athlete_data(FilteredId(), input$athlete_ui)
    attach_recovery_metrics(data, df_TS(), FilteredId())
  })
  
  summary_metrics_data <- reactive({
    req(filtered_SBS_athlete(), input$set.Boat)
    if (nrow(filtered_SBS_athlete()) == 0) return(NULL)
    
    rates_sel <- tryCatch({
      if (!is.null(input$set.Rate) && !"All Rates" %in% input$set.Rate) {
        input$set.Rate
      } else {
        active_rate_bins()
      }
    }, error = function(e) NULL)
    
    extract_summary_metrics(
      ath_df = filtered_SBS_athlete(),
      bench_df = filtered_SBS(),
      boat_class = input$set.Boat,
      raw_ts = tryCatch(df_TS(), error = function(e) NULL),
      rate_bins = rates_sel
    )
  })
  
  rate_summaries_all <- reactive({
    req(filtered_SBS_athlete(), input$set.Boat)
    rates <- active_rate_bins()
    if (length(rates) == 0) return(list())
    ath_data <- filtered_SBS_athlete()
    bench_data <- filtered_SBS()
    raw_ts <- tryCatch(df_TS(), error = function(e) NULL)
    
    res <- list()
    for (r in rates) {
      ath_r <- ath_data %>% dplyr::filter(Rate.Bin == r)
      if (nrow(ath_r) > 0) {
        ts_r <- if (!is.null(raw_ts) && nrow(raw_ts) > 0) raw_ts %>% dplyr::filter(SessionId %in% unique(ath_r$SessionId)) else NULL
        sm_r <- extract_summary_metrics(
          ath_df = ath_r,
          bench_df = bench_data,
          boat_class = input$set.Boat,
          raw_ts = ts_r,
          rate_bins = r
        )
        if (!is.null(sm_r)) res[[r]] <- sm_r
      }
    }
    res
  })
  
  # 1. Summary KPI Cards
  output$SummaryCards <- renderUI({
    shiny::validate(shiny::need(!is.null(summary_metrics_data()), "Please select an athlete and boat class with biomechanics data."))
    render_summary_kpi_cards(summary_metrics_data())
  })
  
  # 2. Summary Archetype Classification
  output$SummaryArchetype <- renderUI({
    req(summary_metrics_data())
    render_archetype_banner(summary_metrics_data())
  })
  
  # 3. Biomechanical Fingerprint (Radar)
  output$SummaryRadar <- renderPlotly({
    shiny::validate(shiny::need(!is.null(summary_metrics_data()), "No Summary data available."))
    sm <- summary_metrics_data()
    ath_label <- paste0(input$athlete_ui, " (", input$set.Boat, ")")
    
    r_list <- rate_summaries_all()
    show_multi <- is.null(input$set.Rate) || "All Rates" %in% input$set.Rate || length(input$set.Rate) > 1
    if (show_multi && length(r_list) > 1) {
      build_capability_radar(sm$Athlete, sm$Benchmark, ath_label, rate_metrics_list = r_list)
    } else {
      build_capability_radar(sm$Athlete, sm$Benchmark, ath_label)
    }
  })
  
  # 4. Core Capabilities & Stroke Profile Panels
  output$SummaryPanels <- renderPlot({
    shiny::validate(shiny::need(!is.null(summary_metrics_data()), "No Summary data available."))
    render_summary_panels(summary_metrics_data())
  })
  
  # 5. Boat-Class Efficiency Map
  output$SummaryEfficiencyMap <- renderPlotly({
    req(input$set.Boat)
    rates_sel <- tryCatch({
      if (!is.null(input$set.Rate) && !"All Rates" %in% input$set.Rate) input$set.Rate else NULL
    }, error = function(e) NULL)
    only_2km <- isTRUE(input$set.Only2km)
    
    peers <- fetch_boatclass_efficiency_peers(
      boat_class = input$set.Boat,
      rate_bins = rates_sel,
      only_2km = only_2km
    )
    shiny::validate(shiny::need(nrow(peers) > 0, "No Boat-Class peer sessions match the current filters."))
    
    sel_ids <- tryCatch(unique(FilteredId()$SessionId), error = function(e) character(0))
    build_efficiency_map_plotly(
      peers = peers,
      sel_session_ids = sel_ids,
      athlete_name = input$athlete_ui,
      boat_class = input$set.Boat,
      rates_sel = rates_sel,
      only_2km = only_2km
    )
  })
  
  # 6. Metric Glossary & References Context
  output$SummaryContext <- renderUI({
    is_scull <- if (!is.null(input$set.Boat) && nzchar(input$set.Boat)) {
      grepl("x", input$set.Boat, ignore.case = TRUE)
    } else TRUE
    render_summary_context(is_scull = is_scull)
  })
  
  
  ### MSK, Trunk & Physiology Dashboard Layouts ###
  
  output$physiology_cards_ui <- renderUI({
    req(input$athlete_ui)
    HTML(render_physiology_dashboard_html(input$athlete_ui, physiology_csv, report_benchmarks, comments_rv(), Club_list, part = "cards"))
  })

  output$physiology_table_ui <- renderUI({
    req(input$athlete_ui)
    HTML(render_physiology_dashboard_html(input$athlete_ui, physiology_csv, report_benchmarks, comments_rv(), Club_list, part = "table"))
  })

  output$msk_dashboard_ui <- renderUI({
    req(input$athlete_ui)
    HTML(render_msk_dashboard_html(input$athlete_ui, MSK_csv, report_benchmarks, comments_rv()))
  })
  
  output$trunk_dashboard_ui <- renderUI({
    req(input$athlete_ui)
    HTML(render_trunk_dashboard_html(input$athlete_ui, trunk_csv, report_benchmarks, comments_rv()))
  })
  
  output$strength_dashboard_ui <- renderUI({
    req(input$athlete_ui)
    s_data <- if (exists("strength_test") && !is.null(strength_test) && nrow(strength_test) > 0) {
      strength_test
    } else if (exists("strength_csv") && !is.null(strength_csv) && nrow(strength_csv) > 0) {
      strength_csv
    } else NULL
    
    HTML(render_strength_dashboard_html(input$athlete_ui, s_data, benchmark_lookup, Club_list))
  })

  output$jumps_dashboard_ui <- renderUI({
    req(input$athlete_ui)
    j_data <- if (exists("FDecks_csv") && !is.null(FDecks_csv) && nrow(FDecks_csv) > 0) {
      FDecks_csv
    } else if (exists("strength_test") && !is.null(strength_test) && nrow(strength_test) > 0) {
      strength_test
    } else NULL
    
    HTML(render_jumps_dashboard_html(input$athlete_ui, j_data, benchmark_lookup, Club_list))
  })

  observe({
    req(input$athlete_ui)
    ath_name <- input$athlete_ui
    aid <- NA
    if (exists("Athlete_ID") && "name" %in% names(Athlete_ID)) {
      match_row <- Athlete_ID[tolower(trimws(Athlete_ID$name)) == tolower(trimws(ath_name)), ]
      if (nrow(match_row) > 0 && "athlete_id" %in% names(match_row)) {
        aid <- as.character(match_row$athlete_id[1])
      }
    }
    
    r_data <- domestic_races_db
    
    available_boats <- character(0)
    if (!is.na(aid) && !is.null(r_data) && nrow(r_data) > 0 && "athlete_id" %in% names(r_data)) {
      ath_races <- r_data[as.character(r_data$athlete_id) == as.character(aid), ]
      if (nrow(ath_races) > 0 && "event" %in% names(ath_races)) {
        evs <- na.omit(ath_races$event)
        evs <- evs[nzchar(trimws(evs))]
        available_boats <- sort(unique(trimws(evs)))
      }
    }
    
    choices <- if (length(available_boats) > 0) c("All", available_boats) else c("All")
    cur_sel <- isolate(input$domestic_boat_class_ui)
    new_sel <- if (!is.null(cur_sel) && cur_sel %in% choices) cur_sel else "All"
    
    updateSelectizeInput(session, "domestic_boat_class_ui", choices = choices, selected = new_sel)

    # Default benchmark standard to athlete's current category
    ath_cat_row <- Athletes_master[tolower(trimws(Athletes_master$name)) == tolower(trimws(ath_name)), , drop = FALSE]
    def_age <- "Open / SNR"
    if (nrow(ath_cat_row) > 0 && "category" %in% names(ath_cat_row) && !is.na(ath_cat_row$category[1])) {
      cat_u <- toupper(trimws(as.character(ath_cat_row$category[1])))
      if (grepl("U19|JUN|JNR", cat_u)) def_age <- "U19"
      else if (grepl("U23|U21", cat_u)) def_age <- "U23"
    }
    updateSelectizeInput(session, "domestic_age_cat_ui", selected = def_age)
  })

  output$domestic_racing_plot <- renderPlotly({
    req(input$athlete_ui)
    p <- build_domestic_racing_plot(
      ath_name      = input$athlete_ui,
      races_df      = domestic_races_db,
      finals_bm_df  = domestic_finals_bm_db,
      athlete_id_df = Athlete_ID,
      boat_filter   = input$domestic_boat_class_ui %||% "All",
      age_standard  = input$domestic_age_cat_ui %||% "Open / SNR"
    )
    shiny::validate(shiny::need(!is.null(p), "No domestic race results available for this selection."))
    p
  })

  output$domestic_racing_dashboard_ui <- renderUI({
    req(input$athlete_ui)
    boat_sel <- input$domestic_boat_class_ui
    HTML(render_domestic_racing_dashboard_html(input$athlete_ui, domestic_races_db, Athlete_ID, boat_filter = boat_sel))
  })
  
  
  ### Physiology Spider Plot ###
  
  output$spider <- renderPlotly({
    req(input$athlete_ui)
    
    test_order <- c("2000", "5000", "30minR20", "4mmol", "2mmol")
    selected_athlete <- input$athlete_ui
    
    most_recent_profile_raw <- db %>%
      dplyr::filter(name == selected_athlete) %>%
      group_by(Test) %>%
      slice_max(order_by = date, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(name, sex, date, Test, Name_Label, Power, Score, Time_or_Split) %>%
      mutate(Test = as.character(Test))
    
    best_profile_raw <- db %>%
      dplyr::filter(name == selected_athlete) %>%
      group_by(Test) %>%
      slice_max(order_by = Score, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(name, sex, date, Test, Name_Label, Power, Score, Time_or_Split) %>%
      mutate(Test = as.character(Test))
    
    test_template <- tibble(Test = test_order)
    
    selected_gender <- db %>%
      dplyr::filter(name == selected_athlete) %>%
      slice(1) %>%
      pull(sex)
    
    most_recent_profile <- test_template %>%
      left_join(most_recent_profile_raw, by = "Test") %>%
      mutate(
        name = coalesce(name, selected_athlete),
        sex = coalesce(sex, selected_gender),
        Score = coalesce(Score, 0),
        Power = coalesce(Power, 0),
        Time_or_Split = ifelse(is.na(Time_or_Split), 
                               "No data", as.character(Time_or_Split)),
        Test = factor(Test, levels = test_order)) %>%
      arrange(Test)
    
    best_profile <- test_template %>%
      left_join(best_profile_raw, by = "Test") %>%
      mutate(
        name = coalesce(name, selected_athlete),
        sex = coalesce(sex, selected_gender),
        Score = coalesce(Score, 0),
        Power = coalesce(Power, 0),
        Time_or_Split = ifelse(is.na(Time_or_Split), 
                               "No data", as.character(Time_or_Split)),
        Test = factor(Test, levels = test_order)
      ) %>%
      arrange(Test)
    
    benchmark_gender <- benchmark_lookup %>%
      dplyr::filter(sex == selected_gender) %>%
      mutate(Test = factor(Test, levels = test_order)) %>%
      arrange(Test)
    
    junior_benchmark <- benchmark_gender %>% dplyr::filter(Tier == "Junior") %>% arrange(Test)
    u21_benchmark <- benchmark_gender %>% dplyr::filter(Tier == "U21") %>% arrange(Test)
    u23_benchmark <- benchmark_gender %>% dplyr::filter(Tier == "U23") %>% arrange(Test)
    senior_benchmark <- benchmark_gender %>% dplyr::filter(Tier == "Senior") %>% arrange(Test)
    
    most_recent_vals <- most_recent_profile %>% arrange(Test) %>% pull(Score)
    most_recent_power <- most_recent_profile %>% arrange(Test) %>% pull(Power)
    most_recent_time <- most_recent_profile %>% arrange(Test) %>% pull(Time_or_Split)
    most_recent_date <- most_recent_profile %>% arrange(Test) %>% pull(date)
    
    best_vals <- best_profile %>% arrange(Test) %>% pull(Score)
    best_power <- best_profile %>% arrange(Test) %>% pull(Power)
    best_time <- best_profile %>% arrange(Test) %>% pull(Time_or_Split)
    best_date <- best_profile %>% arrange(Test) %>% pull(date)
    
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
      "Date: ", most_recent_date_label)
    
    best_hover <- paste0(
      "<b>", theta_vals, "</b><br>",
      "Score: ", best_vals, "<br>",
      "Power: ", round(best_power, 0), " W<br>",
      "Time/Split: ", format_split(best_time), "<br>",
      "Date: ", best_date_label)
    
    junior_hover <- paste0("<b>", theta_vals, "</b><br>Score: 25<br>Power: ", 
                           round(junior_power,0), " W<br>", "Time/Split: ", junior_time)
    u21_hover    <- paste0("<b>", theta_vals, "</b><br>Score: 50<br>Power: ", 
                           round(u21_power,0), " W<br>", "Time/Split: ", u21_time)
    u23_hover    <- paste0("<b>", theta_vals, "</b><br>Score: 75<br>Power: ", 
                           round(u23_power,0), " W<br>", "Time/Split: ", u23_time)
    senior_hover <- paste0("<b>", theta_vals, "</b><br>Score: 100<br>Power: ", 
                           round(senior_power,0), " W<br>", "Time/Split: ", senior_time)
    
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
  
}

# Run the application
shinyApp(ui = ui, server = server)

