
# Dialog: Fill Date Gaps

data_book$infill_missing_dates(data_name="data_RDS", date_name="date", factors=c("station_id","station_name"))
# Dialog: Use Date

data_book$split_date(data_name="data_RDS", col_name="date", year_val=TRUE, month_abbr=TRUE, day_in_month=TRUE, day_in_year_366 =TRUE, s_start_month=7)
# Dialog: Define Climatic Data

data_book$define_as_climatic(data_name="data_RDS", key_col_names=c("station_id", "date"), types=c(day="day_in_month", temp_max="TMPMAX", temp_min="TMPMIN", month="month_abbr", rain="PRECIP", station="station_id", year="s_year", doy="s_doy", date="date"))
# Dialog: Start of Rains

year_type <- data_book$get_column_data_types(data_name="data_RDS", columns="s_year")

data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type="factor")
station_type <- data_book$get_column_data_types(data_name="data_RDS", columns="station_id")

data_book$convert_column_to_type(data_name="data_RDS", col_names="station_id", to_type="factor")
data_book$convert_linked_variable(from_data_frame="data_RDS", link_cols=c("s_year", "station_id"))
grouping_by_station <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="station_id"))
grouping_by_station <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="station_id"))
roll_sum_rain <- instatCalculations::instat_calculation$new(type="calculation", function_exp="RcppRoll::roll_sumr(x=PRECIP, n=3, fill=NA, na.rm=FALSE)", result_name="roll_sum_rain", calculated_from=list("data_RDS"="PRECIP"), manipulations=list(grouping_by_station))
rain_day <- instatCalculations::instat_calculation$new(type="calculation", function_exp="PRECIP >= 0.85", result_name="rain_day", calculated_from=list("data_RDS"="PRECIP"))
dry_spell <- instatCalculations::instat_calculation$new(type="calculation", function_exp="instatClimatic::spells(x=rain_day == 0)", result_name="dry_spell", sub_calculations=list(rain_day))
roll_max_dry_spell <- instatCalculations::instat_calculation$new(type="calculation", function_exp="dplyr::lead(x=RcppRoll::roll_maxl(n=21, x=dry_spell, fill=NA))", result_name="roll_max_dry_spell", sub_calculations=list(dry_spell))
conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="((PRECIP >= 0.85) & roll_sum_rain > 20 & roll_max_dry_spell <= 9) | is.na(x=PRECIP) | is.na(x=roll_sum_rain) | is.na(x=roll_max_dry_spell)", sub_calculations=list(roll_sum_rain, roll_max_dry_spell))
grouping_by_year <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="s_year"))
doy_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="s_doy >= 93 & s_doy <= 184", calculated_from=databook::calc_from_convert(x=list(data_RDS="s_doy")))
start_of_rains_doy <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(test=is.na(x=dplyr::first(x=PRECIP)) | is.na(x=dplyr::first(x=roll_sum_rain)) | is.na(x=dplyr::first(x=roll_max_dry_spell)), yes=NA, no=dplyr::first(x=s_doy, default=NA))", result_name="start_rain", save=2)
start_rain_date <- instatCalculations::instat_calculation$new(type="summary", function_exp="dplyr::if_else(condition=is.na(x=dplyr::first(x=PRECIP)) | is.na(x=dplyr::first(x=roll_sum_rain)) | is.na(x=dplyr::first(x=roll_max_dry_spell)), true=as.Date(NA), false=dplyr::first(date, default=NA))", result_name="start_rain_date", save=2)
start_of_rains_status <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(n() > 0, ifelse(dplyr::first(is.na(roll_sum_rain)), NA, TRUE), FALSE)", result_name="start_rain_status", save=2)
start_of_rains_combined <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(grouping_by_station, conditions_filter, grouping_by_year, doy_filter), sub_calculation=list(start_of_rains_doy, start_rain_date, start_of_rains_status))
data_book$run_instat_calculation(calc=start_of_rains_combined, display=FALSE, param_list=list(drop=FALSE))
linked_data_name <- data_book$get_linked_to_data_name("data_RDS", link_cols=c("s_year", "station_id"))

calculated_from_list <- c(setNames("start_rain_status", linked_data_name), setNames("start_rain", linked_data_name))

start_rain_status2 <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(!is.na(start_rain), TRUE, start_rain_status)", calculated_from=calculated_from_list, result_name="start_rain_status", save=2)

start_rain_combined_status_2 <- instatCalculations::instat_calculation$new(type="combination", sub_calculations=list(start_rain_status2))

data_book$run_instat_calculation(calc=start_rain_combined_status_2, display=FALSE, param_list=list(drop=FALSE))
data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type=year_type)
data_book$remove_unused_station_year_combinations(data_name="data_RDS", year="s_year", station="station_id")
data_book$convert_linked_variable(from_data_frame="data_RDS", link_cols=c("s_year", "station_id"))
rm(list=c("start_of_rains_combined", "grouping_by_station", "conditions_filter", "roll_sum_rain", "roll_max_dry_spell", "dry_spell", "rain_day", "grouping_by_year", "doy_filter", "start_of_rains_doy", "start_rain_date", "start_of_rains_status", "year_type", "station_type", "linked_data_name", "calculated_from_list", "start_rain_status2", "start_rain_combined_status_2"))
# Dialog: End of Rains/Season

year_type <- data_book$get_column_data_types(data_name="data_RDS", columns="s_year")

data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type="factor")
station_type <- data_book$get_column_data_types(data_name="data_RDS", columns="station_id")

data_book$convert_column_to_type(data_name="data_RDS", col_names="station_id", to_type="factor")
data_book$convert_linked_variable(from_data_frame="data_RDS", link_cols=c("s_year", "station_id"))
rain_min <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(test=is.na(x=PRECIP), yes=0, no=PRECIP)", result_name="rain_min", calculated_from=list("data_RDS"="PRECIP"))
wb_min <- instatCalculations::instat_calculation$new(type="calculation", function_exp="purrr::accumulate(.f= ~ pmin(pmax(..1 + ..2, 0), 100), .x=tail(x=rain_min - 5, n=-1), .init=0)", result_name="wb_min", sub_calculations=list(rain_min))
rain_max <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(test=is.na(x=PRECIP), yes=100, no=PRECIP)", result_name="rain_max", calculated_from=list("data_RDS"="PRECIP"))
wb_max <- instatCalculations::instat_calculation$new(type="calculation", function_exp="purrr::accumulate(.f= ~ pmin(pmax(..1 + ..2, 0), 100), .x=tail(x=rain_max - 5, n=-1), .init=0)", result_name="wb_max", sub_calculations=list(rain_max))
wb <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(test=(wb_min != wb_max) | is.na(x=PRECIP), yes=NA, no=wb_min)", result_name="wb", sub_calculations=list(wb_min, wb_max))
conditions_check <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse((wb <= 0.5) | is.na(x=PRECIP), 1, 0)", result_name="conditions_check", sub_calculations=list(wb))
conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="conditions_check == 1", sub_calculations=list(conditions_check))
grouping_by_station_year <- instatCalculations::instat_calculation$new(type="by", calculated_from=list("data_RDS"="station_id","data_RDS"="s_year"))
doy_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="s_doy >= 245 & s_doy <= 366", calculated_from=databook::calc_from_convert(x=list(data_RDS="s_doy")))
end_season <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(test=is.na(x=dplyr::first(x=wb)), yes=NA, no=dplyr::first(x=s_doy))", result_name="end_season", calculated_from=list("data_RDS"="s_doy"), save=2)
end_season_date <- instatCalculations::instat_calculation$new(type="summary", function_exp="dplyr::if_else(condition=is.na(x=dplyr::first(x=wb)), true=as.Date(NA), false=dplyr::first(x=date))", result_name="end_season_date", save=2)
end_of_season_combined <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(conditions_filter, grouping_by_station_year, doy_filter), sub_calculations=list(end_season, end_season_date))
data_book$run_instat_calculation(display=FALSE, param_list=list(drop=FALSE), calc=end_of_season_combined)
conditions_filter <- instatCalculations::instat_calculation$new(type="filter", function_exp="conditions_check == 1 | is.na(conditions_check) | conditions_check == 0", sub_calculations=list(conditions_check))

end_season_status <- instatCalculations::instat_calculation$new(type="summary", function_exp="ifelse(n() == 0, NA, ifelse(all(conditions_check == 0, na.rm=TRUE), FALSE, NA))", calculated_from=list("data_RDS"="s_doy"), result_name="end_season_status", sub_calculations=list(conditions_check), save=2)

end_of_season_combined_status <- instatCalculations::instat_calculation$new(type="combination", manipulations=list(conditions_filter, grouping_by_station_year, doy_filter), sub_calculations=list(end_season_status))

data_book$run_instat_calculation(display=FALSE, param_list=list(drop=FALSE), calc=end_of_season_combined_status)
linked_data_name <- data_book$get_linked_to_data_name("data_RDS", link_cols=c("s_year", "station_id"))

calculated_from_list <- c(setNames("end_season_status", linked_data_name), setNames("end_season", linked_data_name))

end_season_status_2 <- instatCalculations::instat_calculation$new(type="calculation", function_exp="ifelse(!is.na(end_season), TRUE, end_season_status)", calculated_from=calculated_from_list, result_name="end_season_status", save=2)

end_season_combined_status_2 <- instatCalculations::instat_calculation$new(type="combination", sub_calculations=list(end_season_status_2))

data_book$run_instat_calculation(display=FALSE, param_list=list(drop=FALSE), calc=end_season_combined_status_2)
data_book$convert_column_to_type(data_name="data_RDS", col_names="s_year", to_type=year_type)
data_book$convert_column_to_type(data_name=linked_data_name, col_names="s_year", to_type=year_type)
data_book$remove_unused_station_year_combinations(data_name="data_RDS", year="s_year", station="station_id")
rm(list=c("end_of_season_combined", "conditions_filter", "conditions_check", "wb", "wb_min", "rain_min", "wb_max", "rain_max", "grouping_by_station_year", "doy_filter", "end_season", "end_season_date", "year_type", "station_type", "end_season_status", "end_of_season_combined_status", "linked_data_name", "calculated_from_list", "end_season_status_2", "end_season_combined_status_2"))