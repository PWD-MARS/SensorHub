
# This is a standalone sensor app to manage all HOBO sensor operations, inventory and testing independently 
# Developer: RFE
# Started: 7/7/2025

#0.0: load libraries --------------
#shiny
library(shiny)
#pool for database connections
library(pool)
#odbc for database connections
library(odbc)
#DBI
library(DBI)
#tidyverse for data manipulations
library(tidyverse)
#shinythemes for colors
library(shinythemes)
#lubridate to work with dates
library(lubridate)
#shinyjs() to use easy java script functions
library(shinyjs)
#dropdownButton() for summary table in sensors tab
library(shinyWidgets)
#accordions to improve sidebars
library(bslib)
#DT for datatables
library(DT)
#reactable for reactable tables
library(reactable)
#package version control
library(renv)
library(openxlsx)


# DB connections & functions
poolConn <- dbPool(RPostgres::Postgres(),
                   host = "PWDMARSDBS1.pwd.phila.local",
                   port = 5434,
                   dbname = "z_sandbox_mdg_20261209",
                   user = Sys.getenv("admin_uid"),
                   password = Sys.getenv("admin_pwd")
)

#1 read repair spreadsheet
repairs <- openxlsx::read.xlsx("//pwdoows/oows/Watershed Sciences/GSI Monitoring/01 Admin/02 Equipment/03 Water Level/HOBO Water Level Sensors/02 Sensor Repair/Multiyear Repair Logs/Sensor_inventory_2026-10-08.xlsx",
                               detectDates = TRUE) |>
  select(sensor_serial = 1,
         model_number = 2, 
         date_purchased = 3,
         last_date_of_service = 4)


#Pull sensor status history
statusquery <- "SELECT a.sensor_serial, a.date, a.sensor_status_lookup_uid, b.sensor_status 
	FROM sensors.tbl_sensor_status_log a 
left join sensors.tbl_sensor_status_lookup b 
	on a.sensor_status_lookup_uid = b.sensor_status_lookup_uid 
	order by sensor_serial asc, date asc"
status_history <- dbGetQuery(poolConn, statusquery)

#Synthetic repair dates
status_sheetrepairs <- left_join(status_history, repairs, by = "sensor_serial") |>
  mutate(last_date_of_service = ymd(last_date_of_service)) 

sequence_repairs <- data.frame(NULL)

for(i in unique(status_sheetrepairs$sensor_serial)){

  #Date out for repairs
  #Skip if no repair status
  date_out <- filter(status_sheetrepairs, 
                     sensor_serial == i,
                     sensor_status_lookup_uid %in% c(3)) |>
    pull(date) |>
    max()
  
  if(is.na(date_out)){
    next
  }
  
  if(date_out == -Inf) {
    next
  }
  
  date_back <- filter(status_sheetrepairs,
                      sensor_serial == i,
                      sensor_status_lookup_uid %in% c(1, 6),
                      date > date_out) |>
    pull(date) |>
    min()
  
  #If sensor not back yet, skip
  if(date_back == Inf){
    next
  }
  
  synthetic_repair <- data.frame(sensor_serial = i, synthetic_repair_date = date_back)
  sequence_repairs <- rbind(sequence_repairs, synthetic_repair)
}

final_dates <- left_join(status_sheetrepairs, sequence_repairs) |>
  transmute(sensor_serial, 
            `Date Purchased` = date_purchased, 
            `Repaired By Onset (Recorded)` = last_date_of_service, 
            `Repaired by Onset (Assumed)` = synthetic_repair_date) |>
  tidyr::pivot_longer(cols = 2:4) |>
  select(sensor_serial, repair_status = name, repair_date = value) |>
  rowwise() |>
  mutate(repair_lookup_uid = ifelse(repair_status == "Date Purchased", 1, 2)) |>
  ungroup() |>
  filter(!is.na(repair_date))

dbWriteTable(poolConn, Id(schema = "sensors", table = "test_sensor_repair_dates"), final_dates, append = TRUE, row.names = FALSE)
