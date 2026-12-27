# The records and results that travel with the document.
# Kim + Claude, 2026-12-22/24.

#' First flowering and full bloom in Tokyo and Kyoto, 2011-2026
#'
#' The dates the Japan Meteorological Agency's observers recorded for the
#' Somei-yoshino sample tree in each city.
#'
#' @format A data frame, one row for each city and year: `city`, `year`,
#'   `first` (first flowering) and `full` (full bloom), as dates.
#' @source Japan Meteorological Agency, tables of first flowering and full
#'   bloom (read 2026-12-22); 2026 from the agency's status page and press
#'   reports.
"bloom_dates"

#' First flowering in Tokyo and Kyoto, 1953-2026
#'
#' The agency's long record of first flowering of the sample tree in each
#' city. The 1991-2020 normal dates are March 24 for Tokyo and March 26 for
#' Kyoto.
#'
#' @format A data frame, one row for each city and year: `city`, `year` and
#'   `first`, a date.
#' @source Japan Meteorological Agency, cherry flowering tables (read
#'   2026-12-24).
"first_flowering"

#' Daily mean temperature at the Tokyo and Kyoto stations
#'
#' The readings as published: November to April of each season from
#' November 1952 to April 2026. Tokyo's station moved on December 2, 2014;
#' [model_temps()] allows for that.
#'
#' @format A data frame: `city`, `date` and `tmean`, in degrees Celsius.
#' @source Japan Meteorological Agency, daily station tables (read
#'   2026-12-24).
"station_temps"

#' Gridded daily mean temperature at the two stations' locations
#'
#' A reconstruction of past weather on a grid, November 2010 to May 2026.
#' It was the first thermometer tried, and it is what shows the step in
#' Tokyo's station record.
#'
#' @format A data frame: `city`, `date` and `tmean`, in degrees Celsius.
#' @source Open-Meteo historical weather archive (read 2026-12-24), CC BY 4.0.
"gridded_temps"

#' Winter temperature at seven reference stations and in the two cities
#'
#' The mean temperature of November through January before each spring,
#' 1953-2026: the average of seven stations chosen for having little city
#' warming (Choshi, Fushiki, Sakai, Hamada, Tadotsu, Izuhara and Naze), and
#' each city's own station, with Tokyo held at its old site's level.
#'
#' @format A data frame, one row for each spring: `season`,
#'   `seven_stations`, `tokyo_own` and `kyoto_own`, in degrees Celsius.
#' @source Japan Meteorological Agency, monthly and daily station tables
#'   (read 2026-12-24). The seven stations are those of Aono and Murakami
#'   (2017), Climate in Biosphere 17: 25-33.
"winter_temps"

#' Published forecasts for the spring of 2027
#'
#' Each forecast issue, kept as a dated series. As released with the
#' package; the document's dashboard carries later issues.
#'
#' @format A data frame: `issued`, `source`, `city`, `first` and `full`.
#' @source Japan Meteorological Corporation (JMC), cherry blossom forecasts.
"forecasts"

#' Three plans for one trip
#'
#' The plan the trip began with, the same dates turned around, and the plan
#' as booked.
#'
#' @format A data frame, one row for each stay: `plan`, `city`, and the first
#'   and last day of the stay, `from` and `to`, as month-day text.
"trip_plans"

#' Seasonal events for the place-and-calendar sketch
#'
#' Where each event sits, from 0 to 1, by how long its viewing window stays
#' open and how well its dates can be known ahead. These are judgments.
#'
#' @format A data frame: `event`, `window`, `known_ahead` and `focus` (TRUE
#'   for the event the document is about).
"seasonal_events"

#' The typical miss at each step of working out the dates
#'
#' How far off the estimate of first flowering was as the method was
#' improved, step by step. Each year was estimated by a fit that had never
#' seen it.
#'
#' @format A data frame: `step`, `judged_on` (the years), and the typical
#'   miss in days for `Tokyo` and `Kyoto`.
"steps_taken"

#' The winter step, tried several ways
#'
#' Results for a fixed starting day, a starting day shifted by the winter's
#' temperature over three sets of months, and a count of cold days.
#'
#' @format A data frame: `city`, `model`, `years`, `rmse` (the typical miss
#'   in days), `mean_abs`, `lean`, `within_2`, `worst`, `rmse_2011_2026` and
#'   `miss_2024`.
"chill_tests"

#' The winter read from seven other stations
#'
#' The typical miss when the winter step is read from the city's own
#' station, from the seven reference stations of Aono and Murakami (2017),
#' and under their method as published.
#'
#' @format A data frame: `city`, `model`, `all74` (the typical miss in days
#'   over 1953-2026), `lean`, `within_2`, `y1961_2010`, `y2011_2026`,
#'   `forward`, `forward_lean`, `forward_n` and `worst`.
"winter_tests"

#' The fitted two-step settings for Tokyo and Kyoto
#'
#' The result of [fit_two_steps()] on 1953-2026, as [fit_summary()] gives it.
#'
#' @format A data frame, one row for each city: `city`; the settings `k`,
#'   `start` (day of the year), `slope` (days per degree), `threshold` and
#'   `usual_winter`; then `years`, `typical_miss`, `lean`, `within_2`,
#'   `miss_2024`, `recent_average_miss` and `station_step`.
"two_step_fit"

#' How far off the estimate was, by the date it was made
#'
#' The result of [replay_fit()] for both cities, with 15, 20 and 30 earlier
#' years standing in for weather not yet known.
#'
#' @format A data frame: `city`, `members`, `made` (month-day), `season_day`,
#'   `years`, `rmse`, `lean`, `lo`, `hi` and `spread`, in days.
"replay_tests"

#' Steps in who the viewing was for
#'
#' Six dated steps in the history of cherry-blossom viewing in Japan, from a
#' court feast to a national forecast, with whether each was open to the
#' public.
#'
#' @format A data frame: `year`, `what` happened, `who_for`, `public` (TRUE
#'   when the step was open to the public) and `source`.
#' @source The sources named in each row; see the chapter "An Event People
#'   Made" of *Seeing the Blossoms*.
"viewing_milestones"

#' Flowering dates of fifty cherry cultivars
#'
#' Ten-year average dates of first flowering, full bloom and the end of
#' flowering for fifty cultivars grown at one site in Tachikawa, Tokyo,
#' 1995 to 2004, with each date also counted in days from the first
#' flowering of Somei-yoshino at the same site.
#'
#' @format A data frame: `cultivar`; `first`, `full` and `end` as month-day
#'   text; `days_first`, `days_full` and `days_end`, days from Somei-yoshino's
#'   first flowering; `flagged` (TRUE where the paper's own figures raise a
#'   doubt) and `note`.
#' @source Iijima, T. 2004. Flowering periods of 50 cherry cultivars planted at
#'   the Tokyo Metropolitan Agricultural Experiment Station (1995-2004).
#'   <https://www.tokyo-aff.or.jp/uploaded/attachment/7497.pdf>
"cultivar_dates"

#' When each place is worth going for
#'
#' For fifteen places in Tokyo and Kyoto, what flowers there and the days
#' it is worth going for, counted from the day Somei-yoshino first flowers
#' in that city (day 0).
#'
#' @format A data frame: `city`, `place`, `kind` (early, main, weeping or
#'   late), `item` (what a source says is there), `from` and `to` (days),
#'   `basis` (T: from [cultivar_dates]; S: the place's own usual period; O: a
#'   few dated reports) and `rough` (TRUE where a stand-in cultivar was used).
#' @source The places' own pages and listings, read 2026-12-22 to 2026-12-25; see the
#'   chapter "Varieties and Places" of *Seeing the Blossoms*.
"place_windows"

#' How crowded each place is
#'
#' A rating for weekdays and for weekends and holidays on four steps:
#' 1 uncrowded, 2 somewhat crowded, 3 crowded, 4 very crowded.
#'
#' @format A data frame: `city`, `place`, `weekday`, `weekend` (NA where no
#'   rating was found) and `entry` (fee and opening notes).
#' @source Weathernews cherry pages for each place, 2026 season.
"place_crowding"

#' Where the places are
#'
#' A centre point for each of the fifteen places, and for the main station
#' of each city as a landmark.
#'
#' @format A data frame: `city`, `place`, `lat`, `lon` and `role` ("place"
#'   or "station").
#' @source OpenStreetMap, by way of its Nominatim search, 2026-12-24 and 2026-12-25.
#'   (c) OpenStreetMap contributors.
"place_sites"

#' One forecaster's dates, issue by issue, over eight seasons
#'
#' The first-flowering forecasts of the Japan Meteorological Corporation for
#' Tokyo and Kyoto, 2019 to 2026, from the company's own yearly reports on
#' how its forecasts did. Only the issues made before the trees flowered.
#'
#' @format A data frame, one row for each issue and city: `season`, `city`,
#'   `issue` (its number in the season), `issued`, `forecast` (the date it
#'   gave), `actual`, `error` (forecast minus actual, in days) and
#'   `from_normal` (actual minus the normal date the report used).
#' @source Japan Meteorological Corporation, yearly accuracy reports
#'   (n-kishou.com/corp/pdf/), table of major cities.
"forecast_errors"

#' The first forecast's average miss, by season
#'
#' From the same reports: the average miss of the season's first forecast
#' over the weather agency's sample trees across Japan.
#'
#' @format A data frame: `season`, `issued` and `miss` (days).
"forecast_first_miss"

#' Our own estimate, replayed over the forecaster's eight seasons
#'
#' The result of [replay_fit()] for 2019 to 2026, on dates near the
#' forecaster's issues, for the comparison with [forecast_errors].
#'
#' @format A data frame: `city`, `made` (month-day), `years`, `rmse` and
#'   `lean`, in days.
"replay_recent"

#' The dashboard's parts and what keeps each one fresh
#'
#' One row for each thing the dashboard page shows.
#'
#' @format A data frame: `part`, `comes_from`, `changes` (how often),
#'   `kept_fresh_by` and `computer_off` (whether it stays current with the
#'   home computer off).
"dashboard_parts"

#' The history of the dashboard's data repository
#'
#' Each change made to the repository that holds the dashboard's data files,
#' as it stood on 2026-12-26.
#'
#' @format A data frame: `when` (Hawaii time), `by` and `message`.
#' @source github.com/kimbridges/dashboard-data
"dashboard_commits"

#' Old cherry trees and their ages
#'
#' A few famous trees, for the contrast between the long-lived Edohigan and
#' its weeping form and the short-lived Somei-yoshino.
#'
#' @format A data frame: `name`, `place`, `kind`, `planted` (the year, where
#'   a planting is on record), `age` (the age held by tradition, where it is
#'   not) and `note`.
"old_trees"

#' Japan's fresh cherries: grown, imported and eaten
#'
#' Metric tons by marketing year (April to March).
#'
#' @format A data frame: `year`, `forecast` (whether the row is a forecast),
#'   `production`, `imports`, `exports` and `consumed`.
#' @source USDA Foreign Agricultural Service, Japan Stone Fruit Annual,
#'   report JA2026-0053, 2026-08-19.
"japan_cherry_supply"

#' The weather of late March and early April, day by day
#'
#' Daily readings at the Tokyo and Kyoto weather stations for March and
#' April of 1991 to 2026, with each day sorted into dry, some rain or wet.
#'
#' @format A data frame: `city`, `date`, `rain` (mm in the 24 hours), `tmax`
#'   and `tmin` (degrees C), `gust` (the strongest gust, m/s), `sun` (hours of
#'   sunshine), `daytime` (dry, some rain or wet, by [day_kind()]) and
#'   `observer` (the same three words read from the agency's own summary of
#'   the weather from 06:00 to 18:00; kept for comparison, not used).
#' @source Japan Meteorological Agency, past weather data search, daily
#'   values for the Tokyo and Kyoto stations; downloaded 2026-12-25.
"spring_weather"

#' The cultural cues to look for
#'
#' A spotter's list for the walk between the trees: foods, goods, emblems,
#' words and customs that carry the cherry blossom.
#'
#' @format A data frame: `where` (where a cue is met), `cue`, `how` (1 overt,
#'   2 in between, 3 subtle), `city` (Tokyo, Kyoto or Both) and `look_for`.
#' @source Compiled for the chapter "Beyond the Trees" of *Seeing the
#'   Blossoms*; the chapter lists the sources.
"cultural_cues"

#' Fresh cherries at Tokyo's wholesale market
#'
#' Three weeks of 2026 for Sato Nishiki cherries from Yamagata: the first
#' hothouse fruit of May and the open-field fruit of June.
#'
#' @format A data frame: `from` and `to` (the week), `arrivals` (tons a day
#'   over all the city's markets), `pack_kg` (the weight of one pack) and
#'   `price` (the middle negotiated price of a pack at Ota market, in yen).
#' @source Tokyo Metropolitan Central Wholesale Market, weekly reports on
#'   fruit and vegetables, May and June 2026.
"cherry_market"
