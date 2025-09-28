# devtools::install_github("IDEMSInternational/databook")
# devtools::install_github("IDEMSInternational/rpicsa")
# devtools::install_github("IDEMSInternational/instatExtras")
devtools::install_github("IDEMSInternational/epicsawrap")
devtools::install_github("IDEMSInternational/epicsawrap", force=TRUE)
devtools::install_github("IDEMSInternational/instatClimatic")

library(databook)
library(tidyverse)
#library(rpicsa)
#library(instatExtras)
library(epicsawrap)

# Initialising R (e.g Loading R packages)

# setwd(dir="C:/Users/jkmus/source/repos/Instat/instat/bin/x64/Debug/static/InstatObject/R")

# source(file="Rsetup.R")

data_book <- DataBook$new()

## Set up: Importing Mansa daily data already organised using R-Instat
mansa_daily <- readRDS(file="C:/Users/jkmus/OneDrive - IDEMS International/Desktop/crop_probability_calculations/mansa_daily.rds")
data_book$import_RDS(data_RDS = mansa_daily)
rm(mansa_daily)
data_book$get_data_names()
View(data_book$get_data_frame("data_RDS"))

# ## Set up: Getting the data from Climsoft
# 
# # Connect database connection.
# data_book$database_connect(dbname="mariadb_climsoft_db_v4_malawi", host="35.187.47.59", port=3306, user="root")
# # Dialog: Import From Climsoft
# 
# data_book$import_climsoft_data(table="observationfinal", station_filter_column="stationName", stations=c("Nkhotakota Met","Kasungu Met"), element_filter_column="elementName", elements=c("Temp  daily max","Temp  daily min","rain  daily"), unstack_data=TRUE)
# data_book$get_data_names()
# View(data_book$get_data_frame("data_RDS"))
# # Dialog: Fill Date Gaps
# 
# data_book$infill_missing_dates(data_name="data_RDS", date_name="date", factors=c("station","station_name"))
# # Dialog: Use Date
# 
# data_book$split_date(data_name="data_RDS", col_name="date", year_val=TRUE, month_abbr=TRUE, day_in_month=TRUE, day_in_year_366 =TRUE, s_start_month=7)

## Dialog: Start of Rains

year_type <- data_book$get_column_data_types(data_name="data_RDS", columns="s_year")
data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type="factor")
station_type <- data_book$get_column_data_types(data_name="data_RDS", columns="station")
data_book$convert_column_to_type(data_name="data_RDS", col_names="station", to_type="factor")
data_book$convert_linked_variable(from_data_frame="data_RDS", link_cols=c("s_year", "station"))
grouping_by_station <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="station"))
grouping_by_station <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="station"))
roll_sum_rain <- instatCalculations::instat_calculation$new(type="calculation", function_exp="RcppRoll::roll_sumr(x=rain, n=3, fill=NA, na.rm=FALSE)", result_name="roll_sum_rain", calculated_from=list("data_RDS"="rain"), manipulations=list(grouping_by_station))
rain_day <- instatCalculations::instat_calculation$new(type="calculation", function_exp="rain >= 0.85", result_name="rain_day", calculated_from=list("data_RDS"="rain"))
dry_spell <- instatCalculations::instat_calculation$new(type="calculation", function_exp="rpicsa::spells(x=rain_day == 0)", result_name="dry_spell", sub_calculations=list(rain_day))
roll_max_dry_spell <- instatCalculations::instat_calculation$new(type="calculation", function_exp="dplyr::lead(x=RcppRoll::roll_maxl(n=21, x=dry_spell, fill=NA))", result_name="roll_max_dry_spell", sub_calculations=list(dry_spell))
conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="((rain >= 0.85) & roll_sum_rain > 20 & roll_max_dry_spell <= 9) | is.na(x=rain) | is.na(x=roll_sum_rain) | is.na(x=roll_max_dry_spell)", sub_calculations=list(roll_sum_rain, roll_max_dry_spell))
grouping_by_year <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="s_year"))
doy_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="s_doy >= 93 & s_doy <= 184", calculated_from=databook::calc_from_convert(x=list(data_RDS="s_doy")))
start_of_rains_doy <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(test=is.na(x=dplyr::first(x=rain)) | is.na(x=dplyr::first(x=roll_sum_rain)) | is.na(x=dplyr::first(x=roll_max_dry_spell)), yes=NA, no=dplyr::first(x=s_doy, default=NA))", result_name="start_rain", save=2)
start_rain_date <- instatCalculations::instat_calculation$new(type="summary", function_exp="dplyr::if_else(condition=is.na(x=dplyr::first(x=rain)) | is.na(x=dplyr::first(x=roll_sum_rain)) | is.na(x=dplyr::first(x=roll_max_dry_spell)), true=as.Date(NA), false=dplyr::first(date, default=NA))", result_name="start_rain_date", save=2)
start_of_rains_status <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(dplyr::n() > 0, ifelse(dplyr::first(is.na(roll_sum_rain)), NA, TRUE), FALSE)", result_name="start_rain_status", save=2)
start_of_rains_combined <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(grouping_by_station, conditions_filter, grouping_by_year, doy_filter), sub_calculation=list(start_of_rains_doy, start_rain_date, start_of_rains_status))
data_book$run_instat_calculation(calc=start_of_rains_combined, display=FALSE, param_list=list(drop=FALSE))
linked_data_name <- data_book$get_linked_to_data_name("data_RDS", link_cols=c("s_year", "station"))
calculated_from_list <- c(setNames("start_rain_status", linked_data_name), setNames("start_rain", linked_data_name))
start_rain_status2 <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(!is.na(start_rain), TRUE, start_rain_status)", calculated_from=calculated_from_list, result_name="start_rain_status", save=2)
start_rain_combined_status_2 <- instatCalculations::instat_calculation$new(type="combination", sub_calculations=list(start_rain_status2))
data_book$run_instat_calculation(calc=start_rain_combined_status_2, display=FALSE, param_list=list(drop=FALSE))
data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type=year_type)
data_book$remove_unused_station_year_combinations(data_name="data_RDS", year="s_year", station="station")
data_book$convert_linked_variable(from_data_frame="data_RDS", link_cols=c("s_year", "station"))
rm(list=c("start_of_rains_combined", "calculated_from_list", "linked_data_name", "station_type", "year_type", "start_of_rains_status", "start_rain_date", "start_of_rains_doy", "doy_filter", "grouping_by_year", "rain_day", "dry_spell", "roll_max_dry_spell", "roll_sum_rain", "conditions_filter", "grouping_by_station", "start_rain_status2", "start_rain_combined_status_2"))
View(data_book$get_data_frame("data_RDS_by_station_s_year"))


# Dialog: End of Rains/Season
#End of season: Capacity of 100mm on 1st March reduces 0.5 with evaporation rate of 5mm per day
year_type <- data_book$get_column_data_types(data_name="data_RDS", columns="s_year")
data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type="factor")
station_type <- data_book$get_column_data_types(data_name="data_RDS", columns="station")
data_book$convert_column_to_type(data_name="data_RDS", col_names="station", to_type="factor")
data_book$convert_linked_variable(from_data_frame="data_RDS", link_cols=c("s_year", "station"))
# 100mm on 1st March reduces 0.5 with evaporation rate of 5mm per day
rain_min <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(test=is.na(x=rain), yes=0, no=rain)", result_name="rain_min", calculated_from=list("data_RDS"="rain"))
wb_min <- instatCalculations::instat_calculation$new(type="calculation", function_exp="purrr::accumulate(.f= ~ pmin(pmax(..1 + ..2, 0), 100), .x=tail(x=rain_min - 5, n=-1), .init=0)", result_name="wb_min", sub_calculations=list(rain_min))
rain_max <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(test=is.na(x=rain), yes=100, no=rain)", result_name="rain_max", calculated_from=list("data_RDS"="rain"))
wb_max <- instatCalculations::instat_calculation$new(type="calculation", function_exp="purrr::accumulate(.f= ~ pmin(pmax(..1 + ..2, 0), 100), .x=tail(x=rain_max - 5, n=-1), .init=0)", result_name="wb_max", sub_calculations=list(rain_max))
wb <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(test=(wb_min != wb_max) | is.na(x=rain), yes=NA, no=wb_min)", result_name="wb", sub_calculations=list(wb_min, wb_max))
conditions_check <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse((wb <= 0.5) | is.na(x=rain), 1, 0)", result_name="conditions_check", sub_calculations=list(wb))
conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="conditions_check == 1", sub_calculations=list(conditions_check))
grouping_by_station_year <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="station","data_RDS"="s_year"))
doy_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="s_doy >= 245 & s_doy <= 366", calculated_from=databook::calc_from_convert(x=list(data_RDS="s_doy")))
end_season <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(test=is.na(x=dplyr::first(x=wb)), yes=NA, no=dplyr::first(x=s_doy))", result_name="end_season", calculated_from=list("data_RDS"="s_doy"), save=2)
end_season_date <- instatCalculations::instat_calculation$new(type="summary", function_exp="dplyr::if_else(condition=is.na(x=dplyr::first(x=wb)), true=as.Date(NA), false=dplyr::first(x=date))", result_name="end_season_date", save=2)
end_of_season_combined <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(conditions_filter, grouping_by_station_year, doy_filter), sub_calculations=list(end_season, end_season_date))
data_book$run_instat_calculation(display=FALSE, param_list=list(drop=FALSE), calc=end_of_season_combined)
#conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="conditions_check == 1 | is.na(conditions_check) | conditions_check == 0", sub_calculations=list(conditions_check))
#end_season_status <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(dplyr::n() == 0, NA, ifelse(all(conditions_check == 0, na.rm=TRUE), FALSE, NA))", calculated_from=list("data_RDS"="s_doy"), result_name="end_season_status", sub_calculations=list(conditions_check), save=2)
#end_of_season_combined_status <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(conditions_filter, grouping_by_station_year, doy_filter), sub_calculations=list(end_season_status))
#data_book$run_instat_calculation(display=FALSE, param_list=list(drop=FALSE), calc=end_of_season_combined_status)
linked_data_name <- data_book$get_linked_to_data_name("data_RDS", link_cols=c("s_year", "station"))
calculated_from_list <- c(setNames("end_season_status", linked_data_name), setNames("end_season", linked_data_name))
#end_season_status_2 <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(!is.na(end_season), TRUE, end_season_status)", calculated_from=calculated_from_list, result_name="end_season_status", save=2)
#end_season_combined_status_2 <- instatCalculations::instat_calculation$new(type="combination", sub_calculations=list(end_season_status_2))
#data_book$run_instat_calculation(display=FALSE, param_list=list(drop=FALSE), calc=end_season_combined_status_2)
data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type=year_type)
data_book$convert_column_to_type(data_name=linked_data_name, col_names="s_year", to_type=year_type)
data_book$remove_unused_station_year_combinations(data_name="data_RDS", year="s_year", station="station")
rm(list=c("end_of_season_combined", "calculated_from_list", "linked_data_name", "end_of_season_combined_status", "end_season_status", "station_type", "year_type", "end_season_date", "end_season", "doy_filter", "grouping_by_station_year", "rain_max", "wb_max", "rain_min", "wb_min", "wb", "conditions_check", "conditions_filter", "end_season_status_2", "end_season_combined_status_2"))
View(data_book$get_data_frame("data_RDS_by_station_s_year"))

# Dialog: Length of Season

length_of_season <- instatCalculations::instat_calculation$new(type="calculation", function_exp="end_season - start_rain", result_name="length", calculated_from=list("data_RDS_by_station_s_year"="start_rain","data_RDS_by_station_s_year"="end_season"), save=2)
length_rains_combined <- instatCalculations::instat_calculation$new(type="combination", sub_calculation=list(length_of_season))
data_book$run_instat_calculation(calc=length_rains_combined, display=FALSE)
rm(list=c("length_rains_combined", "length_of_season"))
View(data_book$get_data_frame("data_RDS_by_station_s_year"))

# Dialog: Export to Google Buckets

epicsawrap::gcs_auth_file(filename="C:/Users/jkmus/OneDrive - IDEMS International/Desktop/Zambia_R/epicsa_token.json")
data_RDS_by_station_s_year <- data_book$get_data_frame(data_name="data_RDS_by_station_s_year")
annual_rainfall <- epicsawrap::reformat_annual_summaries(data=data_RDS_by_station_s_year, station_col="station", year_col="s_year", start_rains_doy_col="start_rain", start_rains_date_col="start_rain_date", end_season_doy_col="end_season", end_season_date_col="end_season_date", season_length_col="length")
epicsawrap::export_r_instat_to_bucket(data_by_year = "data_RDS_by_station_s_year",
                                      station="station", 
                                      rain="rain",
                                      year="s_year", 
                                      annual_rainfall_data = annual_rainfall,
                                      summaries=c("annual_rainfall"), 
                                      include_summary_data=TRUE,
                                      start_rains_column="start_rain", 
                                      end_season_column="end_season", 
                                      seasonal_length_column="length", 
                                      definitions_id="002",
                                      country="zm")

rm(list=c("annual_rain", "mansa_by_station_name_s_year"))


