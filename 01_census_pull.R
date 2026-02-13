#
# Pull demographic
#

rm(list = ls())

library(censusapi)
library(tidycensus)
library(data.table)
library(bea.R)
library(collapse)
library(janitor)
library(tidyr)
library(dplyr)
library(stringr)
library(jsonlite)
library(httr)

# Wages by industry in county level pull ---------------------------------------
path <-  "C:\\Users\\Sophie\\Desktop\\personal_research\\commuting_industry"
mykey <- '8E96FC26-CD61-45D4-8F1B-2A6727156311'

# Get the parameter values required to get data for table SAINC7N: Income by industry 
lines_raw <- beaGet(list(
  'UserID'          = mykey,
  'Method'          = 'GetParameterValuesFiltered', # GetParameterValuesFiltered
  'DatasetName'     = 'REGIONAL',
  'TargetParameter' = 'LineCode',
  'TableName'       = 'CAINC6N' # SAINC7N income by industry 
), asTable = FALSE)

js_lines  <- fromJSON(content(lines_raw, "text"))
line_vals <- data.table::as.data.table(js_lines$BEAAPI$Results$ParamValue)
line_vals <- line_vals[!Desc%in% c("[CAINC6N] Compensation of employees","[CAINC6N] Farm compensation (111-112)",
                                   "[CAINC6N] Wages and salaries","[CAINC6N] Supplements to wages and salaries",
                                   "[CAINC6N] Employer contributions for government social insurance",
                                   "[CAINC6N] Farm compensation (111-112)","[CAINC6N] Nonfarm compensation",
                                   "[CAINC6N] Employer contributions for employee pension and insurance funds")]
lines <- unique(line_vals$Key)

# parse naics values from string descriptions of keys 
line_vals[, start := {
  m <- gregexpr("\\(", Desc)[[1]]
  if (m[1] == -1) NA_integer_ else tail(m, 1)
}, by = seq_len(nrow(line_vals))]

line_vals[, end := {
  m <- gregexpr("\\)", Desc)[[1]]
  if (m[1] == -1) NA_integer_ else tail(m, 1)
}, by = seq_len(nrow(line_vals))]
line_vals[,naics := substr(Desc, start+1, end-1)]
naics <- unique(line_vals[,naics])

# Pull data line by line for each key and corresponding naics 
for (i in 1:length(lines)) {
  lc <- lines[i]
  message(sprintf("i=%d  LineCode=%s", i, lc))
  
  tries <- 0
  max_tries <- 5
  
  repeat {
    tries <- tries + 1
    
    raw <- tryCatch(
      beaGet(list(
        UserID      = mykey,
        Method      = "GetData",
        DatasetName = "REGIONAL",
        TableName   = "CAINC6N",
        GeoFips     = "COUNTY",
        LineCode    = lc,
        Year        = "LAST5"
      ), asTable = TRUE),
      error = function(e) e
    )
    
    if (!inherits(raw, "error")) {
      # success
      raw[, state := substr(GeoFips, 1, 2)]
      raw[, county := substr(GeoFips, 3, 5)]
      raw[, id := lc]
      
      # robust naics mapping by LineCode (NOT naics[i])
      raw[, naics := line_vals[Key == lc, naics][1]]
      
      assign(paste0("raw_", lc), raw)
      break
    }
    
    # failure
    message(sprintf("  FAILED (try %d/%d): %s", tries, max_tries, raw$message))
    
    if (tries >= max_tries) {
      message(sprintf("  Giving up on LineCode %s after %d tries.", lc, max_tries))
      break
    }
    
    message("  Pausing 3 minutes, then retrying...")
    Sys.sleep(3 * 60)
  }
}

dt <- raw_100
for (i in (2:length(lines))){
  print(paste0("appending raw_", lines[i]))
  dt <- rbind(dt, get(paste0("raw_", lines[i])))
}
rm(list = ls(pattern = "^raw_"))

# write final df 
write.csv(dt, paste0(path, "\\data\\CAINC6N_2020-24.csv"), row.names = FALSE)

# Pull ACS county level data on commuting --------------------------------------
names <- data.table(load_variables(2023, "acs5/subject"))
interest <- "\\$"
ofinterest <- (names[grep(interest, names[,label], ignore.case = TRUE)])

# functions --------------------------------------------------------------------
make_list <- function(var){
  assign(paste0( "info"), names[grep(substr(var, 1, nchar(var)-1), names[,name])])
}

getname <- function(var){
  print(names[grep(substr(var, 1, nchar(var)-1), names[,name]),label])
  return(names[grep(substr(var, 1, nchar(var)-1), names[,name]),label])
}

make_prop <- function(df, numerator, denominator){
  df[, paste0(numerator, "_d_", denominator) := get(numerator) / get(denominator)]
}

# data pull --------------------------------------------------------------------
#listCensusApis()

years <- c(2010, 2015, 2023)

states <- c(
  #"01","02","04","05","06","08","09","10","11","12",
  #"13","15","16","17","18","19","20","21","22","23",
  "24","25","26","27","28","29","30","31","32","33"#,
  #"34","35","36","37","38","39","40","41","42","44"#,
  #"45","46","47","48","49","50","51","53","54","55","56"
)

age <- paste((names[grep("Estimate!!Total!!Total population!!AGE!!", names[,label], ignore.case = T), name]), "E", sep="")
comm <- paste((names[grep("Estimate!!Total!!Workers 16 years and over who did not work from home!!TRAVEL TIME TO WORK!!", names[,label], ignore.case = T), name]), "E", sep="")
educ <- paste((names[grep("Estimate!!Total!!AGE BY EDUCATIONAL ATTAINMENT!!Population 18 to 24 years", names[,label], ignore.case = T), name]), "E", sep="")
tran <- paste((names[grep("Estimate!!Total!!Workers 16 years and over!!MEANS OF TRANSPORTATION TO WORK", names[,label], ignore.case = T), name]), "E", sep="")
industry <- paste((names[grep("Estimate!!Total!!Full-time, year-round civilian employed population 16 years and over", names[,label], ignore.case = T), name]), "E", sep="")
income <- paste((names[grep("Estimate!!Total!!Population 16 years and over with earnings!!FULL-TIME, YEAR-ROUND WORKERS WITH EARNINGS!!", names[,label], ignore.case = TRUE, ), name]), "E", sep="")

out_list <- list() 

for (i in seq(years)){
  for (j in seq(states)){
    dt <- getCensus(
      name = "acs/acs5/subject",
      vintage = years[i],
      vars = c("S0101_C01_001E","S0801_C03_046E","S2403_C02_020E",
               #age
               age,
               
               #modes of transit
               tran, 
               
               #commute times 
               comm, 
               
               #industry
               industry, 
               
               income, 
               
               #population
               "S0102PR_C01_001E",
               
               "NAME",
               
               #education"
               educ
      ),
      region = "county:*",
      regionin = paste0("state:", states[j])) |> data.table()
    dt[,year:= years[i]]
    dt[,state:= states[j]]
    assign(paste0("dt_", years[i], "_", states[j]), dt)
    out_list <- c(out_list, paste0("dt_", years[i], "_", states[j]))
  }
}

dt <- dt_2015_24

for (i in seq(states)){
  assign("dt", rbind(dt, get(paste0("dt_2010_", states[i]))))
  assign("dt", rbind(dt, get(paste0("dt_2015_", states[i]))))
  assign("dt", rbind(dt, get(paste0("dt_2023_", states[i]))))
}



# cleaning  --------------------------------------------------------------------

torep <- names(dt)[grep("^S", names(dt))]

names[,hierarchy := str_count(label, "!!")]
for (i in torep){
  split <- strsplit(getname(i), "!!")
  hierarchy <- str_count(getname(i), "!!")
  print(hierarchy)
  n <- (length(split[[1]]))
  split <- split[[1]]
  raw <- split[n]
  names(dt)[grep(i, names(dt))] <- raw #paste0(raw, "_h", hierarchy) q
  dt[,paste0(raw, "_h") := names[name == sub("E", "",i),hierarchy][1]]
}
dt <- dt |> clean_names()

# replace NA and negatives, -6666666 -9999999
all_na_cols <- names(dt)[vapply(dt, function(x) all(is.na(x)), logical(1))]
dt[, (all_na_cols) := NULL]

dt <- dt[, lapply(.SD, function(x) ifelse(x < 0, 0, x)), .SDcols = names(dt)]

write.csv(dt, paste0(path, "\\data\\acs_10_15_23.csv"), row.names = FALSE)
