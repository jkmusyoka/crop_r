# devtools::install_github("IDEMSInternational/databook")
# devtools::install_github("IDEMSInternational/rpicsa", force=TRUE)
# devtools::install_github("IDEMSInternational/instatExtras", force=TRUE)
devtools::install_github("IDEMSInternational/epicsawrap", force=TRUE)

library(databook)
library(tidyverse)

# Initialising R (e.g Loading R packages)

# setwd(dir="C:/Users/jkmus/source/repos/Instat/instat/bin/x64/Debug/static/InstatObject/R")

# source(file="Rsetup.R")

data_book <- DataBook$new()

## Set up: Getting the data from Climsoft

# Connect database connection.
data_book$database_connect(dbname="mariadb_climsoft_db_v4_zambia", host="34.76.136.93", port=3306, user="root")


# Dialog: Import From Climsoft
data_book$import_climsoft_data(table="observationfinal",
                               station_filter_column="stationName",
                               stations=c("CHIPATA MET", "PETAUKE MET"),
                               element_filter_column="elementName",
                               elements=c("Temp  daily max","Temp  daily min"))


# Dialog: Unstack (Pivot Wider)
observations_data <- data_book$get_data_frame(data_name="observations_data")
observations_data_unstacked <- tidyr::pivot_wider(data=observations_data, names_from=element_abbrv, values_from=value)
data_book$import_data(data_tables=list(observations_data_unstacked=observations_data_unstacked))

rm(list=c("observations_data_unstacked", "observations_data"))

# Dialog: Fill Date Gaps
data_book$infill_missing_dates(data_name="observations_data_unstacked", date_name="date", factors=c("station_id","station_name"))

# Dialog: Use Date
data_book$split_date(data_name="observations_data_unstacked", col_name="date", year_val=TRUE, month_abbr=TRUE, day_in_year_366 =TRUE, s_start_month=1)
data_book$get_data_names()
View(data_book$get_data_frame("observations_data_unstacked"))

# Dialog: Climatic Summary by station and year

data_book$calculate_summary(columns_to_summarise=c("TMPMAX","TMPMIN"), 
                            data_name="observations_data_unstacked", 
                            factors=c("station_name", "year"), 
                            na.rm=TRUE, na_type=c("'n'"), j=1, na_max_n=36, 
                            summaries=c("summary_mean", "summary_min", "summary_max"))
View(data_book$get_data_frame("observations_data_unstacked_by_station_name_year"))

# Dialog: Climatic Summary by station, year and month

data_book$calculate_summary(columns_to_summarise=c("TMPMAX","TMPMIN"), 
                            data_name="observations_data_unstacked", 
                            factors=c("station_name", "year", "month_abbr"), 
                            na.rm=TRUE, na_type=c("'n'"), j=1, na_max_n=3, 
                            summaries=c("summary_mean", "summary_min", "summary_max"))
View(data_book$get_data_frame("observations_data_unstacked_by_station_name_year_month_abbr"))

# Dialog: Export to Google Buckets

epicsawrap::gcs_auth_file(filename="C:/Users/jkmus/OneDrive - IDEMS International/Desktop/Zambia_R/epicsa_token.json")
observations_data_unstacked_by_station_name_year <- data_book$get_data_frame(data_name="observations_data_unstacked_by_station_name_year")
annual_temp <- epicsawrap::reformat_temperature_summaries(data=observations_data_unstacked_by_station_name_year, station_col="station_name", year_col="year", mean_tmin_col="mean_TMPMIN", min_tmin_col="min_TMPMIN", max_tmin_col="max_TMPMIN", mean_tmax_col="mean_TMPMAX", min_tmax_col="min_TMPMAX", max_tmax_col="max_TMPMAX")
observations_data_unstacked_by_station_name_year_month_abbr <- data_book$get_data_frame(data_name="observations_data_unstacked_by_station_name_year_month_abbr")
monthly_temp <- epicsawrap::reformat_temperature_summaries(data=observations_data_unstacked_by_station_name_year_month_abbr, station_col="station_name", year_col="year", month_col="month_abbr", mean_tmin_col="mean_TMPMIN", min_tmin_col="min_TMPMIN", max_tmin_col="max_TMPMIN", mean_tmax_col="mean_TMPMAX", min_tmax_col="min_TMPMAX", max_tmax_col="max_TMPMAX")
epicsawrap::export_r_instat_to_bucket(summaries=c("annual_temperature", "monthly_temperature"), data_by_year="observations_data_unstacked_by_station_name_year", data_by_year_month="observations_data_unstacked_by_station_name_year_month_abbr", station="station_name", mean_tmin_column="mean_TMPMIN", min_tmin_column="min_TMPMIN", max_tmin_column="max_TMPMIN", mean_tmax_column="mean_TMPMAX", min_tmax_column="min_TMPMAX", year="year", max_tmax_column="max_TMPMAX", annual_temperature_data=annual_temp, month="month_abbr", include_summary_data=TRUE, monthly_temperature_data=monthly_temp, definitions_id="444", country="zm")
rm(list=c("annual_temp", "observations_data_unstacked_by_station_name_year_month_abbr", "monthly_temp", "observations_data_unstacked_by_station_name_year"))

