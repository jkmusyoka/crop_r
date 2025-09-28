# devtools::install_github("IDEMSInternational/databook")
# devtools::install_github("IDEMSInternational/rpicsa")
# devtools::install_github("IDEMSInternational/instatExtras")
# devtools::install_github("IDEMSInternational/epicsawrap", force=TRUE)
# devtools::install_github("IDEMSInternational/instatClimatic")

library(databook)
library(tidyverse)
#library(rpicsa)
#library(instatExtras)
#library(epicsawrap)

# Initialising R (e.g Loading R packages)

# setwd(dir="C:/Users/jkmus/source/repos/Instat/instat/bin/x64/Debug/static/InstatObject/R")

# source(file="Rsetup.R")

data_book <- DataBook$new()

## Set up: Getting the data from Climsoft

# Connect database connection.
data_book$database_connect(dbname="mariadb_climsoft_db_v4_malawi", host="35.187.47.59", port=3306, user="root")
# Dialog: Import From Climsoft

data_book$import_climsoft_data(table="observationfinal", station_filter_column="stationName", stations=c("Nkhotakota Met","Kasungu Met"), element_filter_column="elementName", elements=c("Temp  daily max","Temp  daily min","Precip  daily"), unstack_data=TRUE)
data_book$get_data_names()

# Dialog: Replace Values
data_book$replace_value_in_data(data_name="observations_unstacked_data", col_names="station_name", old_value="Nkhotakota Met", new_value="Nkhotakota")
data_book$replace_value_in_data(data_name="observations_unstacked_data", col_names="station_name", old_value="Kasungu Met", new_value="Kasungu")
View(data_book$get_data_frame("observations_unstacked_data"))
# Dialog: Fill Date Gaps
data_book$infill_missing_dates(data_name="observations_unstacked_data", date_name="date", factors=c("station_name","station_name"))
# Dialog: Use Date
data_book$split_date(data_name="observations_unstacked_data", col_name="date", year_val=TRUE, month_abbr=TRUE, day_in_month=TRUE, day_in_year_366 =TRUE, s_start_month=7)

## Dialog: Start of Rains
year_type <- data_book$get_column_data_types(data_name="observations_unstacked_data", columns="s_year")
data_book$convert_column_to_type(data_name="observations_unstacked_data", col_names="s_year", to_type="factor")
station_type <- data_book$get_column_data_types(data_name="observations_unstacked_data", columns="station_name")
data_book$convert_column_to_type(data_name="observations_unstacked_data", col_names="station_name", to_type="factor")
data_book$convert_linked_variable(from_data_frame="observations_unstacked_data", link_cols=c("s_year", "station_name"))
grouping_by_station <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("observations_unstacked_data"="station_name"))
grouping_by_station <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("observations_unstacked_data"="station_name"))
roll_sum_rain <- instatCalculations::instat_calculation$new(type="calculation", function_exp="RcppRoll::roll_sumr(x=PRECIP, n=3, fill=NA, na.rm=FALSE)", result_name="roll_sum_rain", calculated_from=list("observations_unstacked_data"="PRECIP"), manipulations=list(grouping_by_station))
rain_day <- instatCalculations::instat_calculation$new(type="calculation", function_exp="PRECIP >= 0.85", result_name="rain_day", calculated_from=list("observations_unstacked_data"="PRECIP"))
dry_spell <- instatCalculations::instat_calculation$new(type="calculation", function_exp="instatClimatic::spells(x=rain_day == 0)", result_name="dry_spell", sub_calculations=list(rain_day))
roll_max_dry_spell <- instatCalculations::instat_calculation$new(type="calculation", function_exp="dplyr::lead(x=RcppRoll::roll_maxl(n=30, x=dry_spell, fill=NA))", result_name="roll_max_dry_spell", sub_calculations=list(dry_spell))
conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="((PRECIP >= 0.85) & roll_sum_rain > 25 & roll_max_dry_spell <= 10) | is.na(x=PRECIP) | is.na(x=roll_sum_rain) | is.na(x=roll_max_dry_spell)", sub_calculations=list(roll_sum_rain, roll_max_dry_spell))
grouping_by_year <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("observations_unstacked_data"="s_year"))
doy_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="s_doy >= 93 & s_doy <= 183", calculated_from=databook::calc_from_convert(x=list(observations_unstacked_data="s_doy")))
start_of_rains_doy <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(test=is.na(x=dplyr::first(x=PRECIP)) | is.na(x=dplyr::first(x=roll_sum_rain)) | is.na(x=dplyr::first(x=roll_max_dry_spell)), yes=NA, no=dplyr::first(x=s_doy, default=NA))", result_name="start_rain", save=2)
start_rain_date <- instatCalculations::instat_calculation$new(type="summary", function_exp="dplyr::if_else(condition=is.na(x=dplyr::first(x=PRECIP)) | is.na(x=dplyr::first(x=roll_sum_rain)) | is.na(x=dplyr::first(x=roll_max_dry_spell)), true=as.Date(NA), false=dplyr::first(date, default=NA))", result_name="start_rain_date", save=2)
start_of_rains_status <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(n() > 0, ifelse(dplyr::first(is.na(roll_sum_rain)), NA, TRUE), FALSE)", result_name="start_rain_status", save=2)
start_of_rains_combined <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(grouping_by_station, conditions_filter, grouping_by_year, doy_filter), sub_calculation=list(start_of_rains_doy, start_rain_date, start_of_rains_status))
data_book$run_instat_calculation(calc=start_of_rains_combined, display=FALSE, param_list=list(drop=FALSE))
linked_data_name <- data_book$get_linked_to_data_name("observations_unstacked_data", link_cols=c("s_year", "station_name"))
calculated_from_list <- c(setNames("start_rain_status", linked_data_name), setNames("start_rain", linked_data_name))
start_rain_status2 <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(!is.na(start_rain), TRUE, start_rain_status)", calculated_from=calculated_from_list, result_name="start_rain_status", save=2)
start_rain_combined_status_2 <- instatCalculations::instat_calculation$new(type="combination", sub_calculations=list(start_rain_status2))
data_book$run_instat_calculation(calc=start_rain_combined_status_2, display=FALSE, param_list=list(drop=FALSE))
data_book$convert_column_to_type(data_name="observations_unstacked_data", col_names="s_year", to_type=year_type)
data_book$remove_unused_station_year_combinations(data_name="observations_unstacked_data", year="s_year", station="station_name")
data_book$convert_linked_variable(from_data_frame="observations_unstacked_data", link_cols=c("s_year", "station_name"))
rm(list=c("start_of_rains_combined", "grouping_by_station", "conditions_filter", "roll_sum_rain", "roll_max_dry_spell", "dry_spell", "rain_day", "grouping_by_year", "doy_filter", "start_of_rains_doy", "start_rain_date", "start_of_rains_status", "year_type", "station_type", "linked_data_name", "calculated_from_list", "start_rain_status2", "start_rain_combined_status_2"))
data_book$get_data_names()
View(data_book$get_data_frame("observations_unstacked_data_by_station_name_s_year"))

## Dialog: End of Rains/Season
year_type <- data_book$get_column_data_types(data_name="observations_unstacked_data", columns="s_year")
data_book$convert_column_to_type(data_name="observations_unstacked_data", col_names="s_year", to_type="factor")
station_type <- data_book$get_column_data_types(data_name="observations_unstacked_data", columns="station_name")
data_book$convert_column_to_type(data_name="observations_unstacked_data", col_names="station_name", to_type="factor")
data_book$convert_linked_variable(from_data_frame="observations_unstacked_data", link_cols=c("s_year", "station_name"))
roll_sum_rain <- instatCalculations::instat_calculation$new(type="calculation", function_exp="RcppRoll::roll_sumr(x=PRECIP, n=1, fill=NA, na.rm=FALSE)", result_name="roll_sum_rain", calculated_from=list("observations_unstacked_data"="PRECIP"))
conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="(roll_sum_rain > 10) | is.na(x=roll_sum_rain)", sub_calculations=list(roll_sum_rain))
grouping_by_station_year <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("observations_unstacked_data"="station_name","observations_unstacked_data"="s_year"))
doy_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="s_doy >= 93 & s_doy <= 305", calculated_from=databook::calc_from_convert(x=list(observations_unstacked_data="s_doy")))
end_rains <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(test=is.na(x=dplyr::last(x=roll_sum_rain)), yes=NA, no=dplyr::last(x=s_doy))", result_name="end_rains", calculated_from=list("observations_unstacked_data"="s_doy"), save=2)
end_rains_date <- instatCalculations::instat_calculation$new(type="summary", function_exp="dplyr::if_else(condition=is.na(x=dplyr::last(x=roll_sum_rain)), true=as.Date(NA), false=dplyr::last(x=date))", result_name="end_rains_date", calculated_from=list("observations_unstacked_data"="date"), save=2)
end_rains_status <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(n() > 0, yes=ifelse(is.na(x=dplyr::last(x=roll_sum_rain)), yes=NA, no=TRUE), no=FALSE)", result_name="end_rains_status", save=2)
end_of_rains_combined <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(conditions_filter, grouping_by_station_year, doy_filter), sub_calculations=list(end_rains, end_rains_date, end_rains_status))
data_book$run_instat_calculation(display=FALSE, calc=end_of_rains_combined, param_list=list(drop=FALSE))
linked_data_name <- data_book$get_linked_to_data_name("observations_unstacked_data", link_cols=c("s_year", "station_name"))

data_book$convert_column_to_type(data_name="observations_unstacked_data", col_names="s_year", to_type=year_type)
data_book$convert_column_to_type(data_name=linked_data_name, col_names="s_year", to_type=year_type)
data_book$remove_unused_station_year_combinations(data_name="observations_unstacked_data", year="s_year", station="station_name")
rm(list=c("end_of_rains_combined", "conditions_filter", "roll_sum_rain", "grouping_by_station_year", "doy_filter", "end_rains", "end_rains_date", "end_rains_status", "year_type", "station_type", "linked_data_name"))
#data_book$get_data_names()
View(data_book$get_data_frame("observations_unstacked_data_by_station_name_s_year"))

# Dialog: PICSA Crops
data_book$crops_definitions(data_name="observations_unstacked_data", year="s_year",
                            station="station_name", rain="PRECIP", day="s_doy",
                            plant_days = seq(from = 93, to = 183, by = 15),
                            plant_lengths=seq(from = 45, to = 180, by = 30),
                            rain_totals=seq(from = 200, to = 1200, by = 50),
                            start_day="start_rain",
                            season_data_name="observations_unstacked_data_by_station_name_s_year",
                            start_check="both", end_day="end_rains")
#saveRDS(file="C:/Users/lclem/OneDrive/Documents/Zambia_data.RDS", object=data_book)

# read in EPICSA token to access google buckets
devtools::install_github("IDEMSInternational/epicsawrap")
library(epicsawrap)
epicsawrap::gcs_auth_file(filename="C:/Users/jkmus/OneDrive - IDEMS International/Desktop/Zambia_R/epicsa_token.json")

# Prepare for buckets
crop_prop <- data_book$get_data_frame(data_name="crop_prop")
View(crop_prop)
crop_prop <- epicsawrap::reformat_crop_success(data=crop_prop, station_col="station_name",
                                               total_rain_col="rain_total", plant_day_col="plant_day",
                                               plant_length_col="plant_length",
                                               prop_success_with_start_col = "prop_success_with_start", prop_success_no_start_col = "prop_success_no_start")
crop_def <- data_book$get_data_frame(data_name="crop_def")
View(crop_def)
crop_def <- epicsawrap::reformat_season_start(data=crop_def, station_col="station_name", year_col="year", plant_day_col="plant_day", plant_day_cond_col="plant_day_cond")
observations_unstacked_data_by_station_name_s_year <- data_book$get_data_frame(data_name="observations_unstacked_data_by_station_name_s_year")
annual_rain <- epicsawrap::reformat_annual_summaries(data=observations_unstacked_data_by_station_name_s_year, station_col="station_name", year_col="s_year", start_rains_doy_col="start_rain", start_rains_date_col="start_rain_date", end_season_doy_col="end_rains", end_season_date_col="end_rains_date")

# Export to Buckets
exported_data <- epicsawrap::export_r_instat_to_bucket(data_by_year = "observations_unstacked_data_by_station_name_s_year",
                                                       summaries=c("crop_success", "start_season"),#, "annual_rainfall"),
                                                       station = "station_name",
                                                       start_rains_column="start_rain",
                                                       crop_data = "crop_def",
                                                       #crop_data_name = "crop_def",
                                                       end_rains_column="end_rains",
                                                       rain="PRECIP", year="s_year",
                                                       crop_success_data=crop_prop,
                                                       season_start_data=crop_def,
                                                       seasonal_length_column="length",
                                                       include_summary_data=TRUE,
                                                       definitions_id="444",
                                                       country="mw")
rm(list=c("crop_prop", "crop_def"))

# Dialog: Save Data As
#saveRDS(file="C:/Users/lclem/OneDrive/Documents/Zambia_data.RDS", object=data_book)
saveRDS(crop_def, "C:/Users/jkmus/OneDrive - IDEMS International/Desktop/crop_probability_calculations/mw_test_crop_def.RDS")


# TODO:
# fix code to work for annual_rainfall when we have end_season
# fix code to work for start_season for MW