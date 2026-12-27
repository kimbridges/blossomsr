# Builds the package data from the files of the cherry_japan project.
# Run from the package folder. Kim + Claude, 2026-12-24.

project <- "G:/My Drive/Projects/cherry_japan"
csv <- function(name) as.data.frame(readr::read_csv(file.path(project, name), show_col_types = FALSE))
keep <- function(...) {
  names <- as.character(substitute(list(...)))[-1]
  for (n in names) save(list = n, file = file.path("data", paste0(n, ".rda")), compress = "xz", version = 2, envir = parent.frame())
}

# the sixteen years and the forecast series, typed in cherry_odds.R
odds <- new.env()
invisible(capture.output(source(file.path(project, "cherry_odds.R"), local = odds)))
b <- odds$bloom
day <- function(year, md) as.Date(paste0(year, "-", md))
bloom_dates <- rbind(data.frame(city = "Tokyo", year = as.integer(b$year), first = day(b$year, b$tokyo_first), full = day(b$year, b$tokyo_full)),
                     data.frame(city = "Kyoto", year = as.integer(b$year), first = day(b$year, b$kyoto_first), full = day(b$year, b$kyoto_full)))
f <- odds$forecast
forecasts <- rbind(data.frame(issued = as.Date(f$issued), source = f$source, city = "Tokyo", first = day(2027, f$tokyo_first), full = day(2027, f$tokyo_full)),
                   data.frame(issued = as.Date(f$issued), source = f$source, city = "Kyoto", first = day(2027, f$kyoto_first), full = day(2027, f$kyoto_full)))

# the long record and the temperatures
ff <- csv("jma_first_flowering.csv")
first_flowering <- data.frame(city = ff$city, year = as.integer(ff$year), first = day(ff$year, ff$first))
st <- csv("jma_station_temps.csv")
station_temps <- st[order(st$city, st$date), c("city", "date", "tmean")]
rownames(station_temps) <- NULL
gridded_temps <- csv("dts_temps.csv")[, c("city", "date", "tmean")]
wm <- csv("dts_winter_measure.csv")
winter_temps <- data.frame(season = as.integer(wm$season), seven_stations = wm$seven_stations, tokyo_own = wm$tokyo_own, kyoto_own = wm$kyoto_own)

# the three plans and the sketch's events
trip_plans <- utils::read.csv(strip.white = TRUE, colClasses = "character", text = "
plan,                         city,  from,  to
\"Kyoto first, leaving April 5\", Kyoto, 03-25, 04-01
\"Kyoto first, leaving April 5\", Tokyo, 04-02, 04-05
\"Tokyo first, leaving April 5\", Tokyo, 03-24, 03-27
\"Tokyo first, leaving April 5\", Kyoto, 03-28, 04-05
\"Tokyo first, leaving April 9\", Tokyo, 03-24, 03-27
\"Tokyo first, leaving April 9\", Kyoto, 03-28, 04-08")
seasonal_events <- utils::read.csv(strip.white = TRUE, text = "
event,                           window, known_ahead, focus
Ranunculus at The Flower Fields, 0.70,   0.93,        FALSE
Tulips at Keukenhof,             0.84,   0.80,        FALSE
Fall color in Kyoto,             0.62,   0.60,        FALSE
Cherry blossoms in Japan,        0.20,   0.26,        TRUE
A desert superbloom,             0.34,   0.09,        FALSE")

# steps in who the viewing was for (chapter "An Event People Made"); sources are in that chapter
viewing_milestones <- utils::read.csv(strip.white = TRUE, text = "
year, what,                   who_for,                             public, source
812,  An emperor's feast,     for his court in Kyoto,              FALSE,  Nihon Koki; Hakushika Memorial Museum of Sake
1594, A warlord's party,      for five thousand guests at Yoshino, FALSE,  History.com (R. Tep); Daigo-ji
1717, A shogun's plantings,   for the townspeople of Edo,          TRUE,   National Diet Library of Japan
1873, The first public parks, for everyone in Tokyo,               TRUE,   Tokyo Metropolitan Government
1912, A city's gift of trees, for another country,                 TRUE,   U.S. National Park Service
1955, A national forecast,    for the whole country at once,       TRUE,   Wikipedia: Cherry blossom front")

# the fifty cultivars and the places that hold them (chapter "Varieties and Places")
vp <- new.env()
invisible(capture.output(suppressMessages(source(file.path(project, "cherry_varieties.R"), local = vp))))
v <- as.data.frame(vp$varieties)
cultivar_dates <- data.frame(cultivar = v$cultivar, first = v$first, full = v$full, end = v$end, days_first = v$d_first, days_full = v$d_full,
                             days_end = v$d_end, flagged = v$check == "yes", note = v$note, stringsAsFactors = FALSE)
invisible(capture.output(suppressMessages(source(file.path(project, "cherry_places.R"), local = vp))))
p <- as.data.frame(vp$places)
place_windows <- data.frame(city = p$city, place = p$place, kind = p$kind, item = p$item, from = as.integer(p$d_from), to = as.integer(p$d_to),
                            basis = p$basis, rough = p$proxy == "yes", stringsAsFactors = FALSE)
k <- as.data.frame(vp$crowding)
place_crowding <- data.frame(city = k$city, place = k$place, weekday = as.integer(k$weekday), weekend = as.integer(k$weekend), entry = k$entry_note,
                             stringsAsFactors = FALSE)

# where the places are: centre points from OpenStreetMap (Nominatim), looked up 2026-12-24 (Maruyama Park 2026-12-25); (c) OpenStreetMap contributors
place_sites <- utils::read.csv(strip.white = TRUE, text = "
city,  place,                       lat,      lon,       role
Tokyo, Ueno Park,                   35.71402, 139.7739,  place
Tokyo, Shinjuku Gyoen,              35.68507, 139.7096,  place
Tokyo, Rikugien,                    35.73340, 139.7463,  place
Tokyo, Koishikawa Korakuen,         35.70536, 139.7491,  place
Tokyo, Koishikawa Botanical Garden, 35.72022, 139.7442,  place
Tokyo, Jindai Botanical Garden,     35.66991, 139.5480,  place
Tokyo, Ueno Station,                35.71404, 139.7771,  station
Kyoto, Kyoto Gyoen,                 35.02340, 135.7632,  place
Kyoto, Hirano Shrine,               35.03238, 135.7325,  place
Kyoto, Nijo Castle,                 35.01401, 135.7485,  place
Kyoto, Kyoto Botanical Garden,      35.04829, 135.7630,  place
Kyoto, Daigo-ji,                    34.95134, 135.8209,  place
Kyoto, Heian Shrine,                35.01607, 135.7829,  place
Kyoto, Haradani-en,                 35.04415, 135.7143,  place
Kyoto, Ninna-ji,                    35.02981, 135.7141,  place
Kyoto, Maruyama Park,               35.00376, 135.7815,  place
Kyoto, Kyoto Station,               34.98474, 135.7577,  station")

# how one forecaster's dates moved, 2019 to 2026 (chapter "The Forecasts as They Move")
# From the Japan Meteorological Corporation's yearly reports on its own forecasts (n-kishou.com/corp/pdf/tec*.pdf),
# the table of major cities: error = forecast first flowering minus the actual date, in days, for each issue before flowering.
fc <- utils::read.csv(strip.white = TRUE, text = "
season, city,  issue, issued,     error
2019,   Tokyo, 1,     2019-01-10, 1
2019,   Tokyo, 2,     2019-01-24, 3
2019,   Tokyo, 3,     2019-02-07, 2
2019,   Tokyo, 4,     2019-02-21, 0
2019,   Tokyo, 5,     2019-02-28, 0
2019,   Tokyo, 6,     2019-03-07, 0
2019,   Tokyo, 7,     2019-03-14, 1
2019,   Tokyo, 8,     2019-03-20, 1
2019,   Kyoto, 1,     2019-01-10, -2
2019,   Kyoto, 2,     2019-01-24, -1
2019,   Kyoto, 3,     2019-02-07, -3
2019,   Kyoto, 4,     2019-02-21, -4
2019,   Kyoto, 5,     2019-02-28, -5
2019,   Kyoto, 6,     2019-03-07, -5
2019,   Kyoto, 7,     2019-03-14, -3
2019,   Kyoto, 8,     2019-03-20, -2
2020,   Tokyo, 1,     2020-01-09, 5
2020,   Tokyo, 2,     2020-01-23, 4
2020,   Tokyo, 3,     2020-02-06, 2
2020,   Tokyo, 4,     2020-02-20, 2
2020,   Tokyo, 5,     2020-02-27, 1
2020,   Tokyo, 6,     2020-03-05, 1
2020,   Tokyo, 7,     2020-03-12, 2
2020,   Kyoto, 1,     2020-01-09, 1
2020,   Kyoto, 2,     2020-01-23, 1
2020,   Kyoto, 3,     2020-02-06, -2
2020,   Kyoto, 4,     2020-02-20, -4
2020,   Kyoto, 5,     2020-02-27, -3
2020,   Kyoto, 6,     2020-03-05, -3
2020,   Kyoto, 7,     2020-03-12, -3
2020,   Kyoto, 8,     2020-03-19, -3
2021,   Tokyo, 1,     2021-01-14, 9
2021,   Tokyo, 2,     2021-01-28, 7
2021,   Tokyo, 3,     2021-02-12, 6
2021,   Tokyo, 4,     2021-02-18, 2
2021,   Tokyo, 5,     2021-02-25, 1
2021,   Tokyo, 6,     2021-03-04, 1
2021,   Tokyo, 7,     2021-03-11, 1
2021,   Kyoto, 1,     2021-01-14, 11
2021,   Kyoto, 2,     2021-01-28, 7
2021,   Kyoto, 3,     2021-02-12, 7
2021,   Kyoto, 4,     2021-02-18, 2
2021,   Kyoto, 5,     2021-02-25, 1
2021,   Kyoto, 6,     2021-03-04, 1
2021,   Kyoto, 7,     2021-03-11, 1
2022,   Tokyo, 1,     2022-01-12, 3
2022,   Tokyo, 2,     2022-01-27, 4
2022,   Tokyo, 3,     2022-02-10, 5
2022,   Tokyo, 4,     2022-02-17, 5
2022,   Tokyo, 5,     2022-02-24, 6
2022,   Tokyo, 6,     2022-03-03, 3
2022,   Tokyo, 7,     2022-03-10, 1
2022,   Tokyo, 8,     2022-03-17, 2
2022,   Kyoto, 1,     2022-01-12, 1
2022,   Kyoto, 2,     2022-01-27, 4
2022,   Kyoto, 3,     2022-02-10, 5
2022,   Kyoto, 4,     2022-02-17, 4
2022,   Kyoto, 5,     2022-02-24, 5
2022,   Kyoto, 6,     2022-03-03, 3
2022,   Kyoto, 7,     2022-03-10, 2
2022,   Kyoto, 8,     2022-03-17, 2
2023,   Tokyo, 1,     2023-01-11, 8
2023,   Tokyo, 2,     2023-01-26, 7
2023,   Tokyo, 3,     2023-02-09, 7
2023,   Tokyo, 4,     2023-02-16, 4
2023,   Tokyo, 5,     2023-02-24, 4
2023,   Tokyo, 6,     2023-03-02, 2
2023,   Tokyo, 7,     2023-03-09, 1
2023,   Kyoto, 1,     2023-01-11, 10
2023,   Kyoto, 2,     2023-01-26, 10
2023,   Kyoto, 3,     2023-02-09, 10
2023,   Kyoto, 4,     2023-02-16, 7
2023,   Kyoto, 5,     2023-02-24, 6
2023,   Kyoto, 6,     2023-03-02, 6
2023,   Kyoto, 7,     2023-03-09, 5
2023,   Kyoto, 8,     2023-03-16, 2
2024,   Tokyo, 1,     2024-01-10, -6
2024,   Tokyo, 2,     2024-01-25, -7
2024,   Tokyo, 3,     2024-02-08, -7
2024,   Tokyo, 4,     2024-02-15, -6
2024,   Tokyo, 5,     2024-02-22, -8
2024,   Tokyo, 6,     2024-02-29, -7
2024,   Tokyo, 7,     2024-03-07, -6
2024,   Tokyo, 8,     2024-03-14, -5
2024,   Tokyo, 9,     2024-03-21, -7
2024,   Tokyo, 10,    2024-03-28, 0
2024,   Kyoto, 1,     2024-01-10, -6
2024,   Kyoto, 2,     2024-01-25, -6
2024,   Kyoto, 3,     2024-02-08, -6
2024,   Kyoto, 4,     2024-02-15, -5
2024,   Kyoto, 5,     2024-02-22, -7
2024,   Kyoto, 6,     2024-02-29, -7
2024,   Kyoto, 7,     2024-03-07, -6
2024,   Kyoto, 8,     2024-03-14, -4
2024,   Kyoto, 9,     2024-03-21, -5
2024,   Kyoto, 10,    2024-03-28, 0
2025,   Tokyo, 1,     2025-01-09, 0
2025,   Tokyo, 2,     2025-01-23, 0
2025,   Tokyo, 3,     2025-02-06, 0
2025,   Tokyo, 4,     2025-02-13, 1
2025,   Tokyo, 5,     2025-02-20, 1
2025,   Tokyo, 6,     2025-02-27, 0
2025,   Tokyo, 7,     2025-03-06, -1
2025,   Tokyo, 8,     2025-03-13, 2
2025,   Tokyo, 9,     2025-03-21, 0
2025,   Kyoto, 1,     2025-01-09, 0
2025,   Kyoto, 2,     2025-01-23, 0
2025,   Kyoto, 3,     2025-02-06, 2
2025,   Kyoto, 4,     2025-02-13, 3
2025,   Kyoto, 5,     2025-02-20, 3
2025,   Kyoto, 6,     2025-02-27, 2
2025,   Kyoto, 7,     2025-03-06, 2
2025,   Kyoto, 8,     2025-03-13, 3
2025,   Kyoto, 9,     2025-03-21, 2
2026,   Tokyo, 1,     2025-12-18, 0
2026,   Tokyo, 2,     2026-01-08, 1
2026,   Tokyo, 3,     2026-01-22, 3
2026,   Tokyo, 4,     2026-02-05, 1
2026,   Tokyo, 5,     2026-02-19, 2
2026,   Tokyo, 6,     2026-02-26, -1
2026,   Tokyo, 7,     2026-03-05, 0
2026,   Tokyo, 8,     2026-03-12, 0
2026,   Kyoto, 1,     2025-12-18, 1
2026,   Kyoto, 2,     2026-01-08, 2
2026,   Kyoto, 3,     2026-01-22, 2
2026,   Kyoto, 4,     2026-02-05, 1
2026,   Kyoto, 5,     2026-02-19, 2
2026,   Kyoto, 6,     2026-02-26, -1
2026,   Kyoto, 7,     2026-03-05, 0
2026,   Kyoto, 8,     2026-03-12, 0
2026,   Kyoto, 9,     2026-03-19, 0")
fc$issued <- as.Date(fc$issued)
fc <- merge(fc, data.frame(season = bloom_dates$year, city = bloom_dates$city, actual = bloom_dates$first), by = c("season", "city"))
fc <- fc[order(fc$season, match(fc$city, c("Tokyo", "Kyoto")), fc$issue), ]
# the normal date each report measured against: the 1981-2010 normals for the 2019 and 2020 seasons (Tokyo March 26, Kyoto March 28),
# the 1991-2020 normals from the 2021 season on (Tokyo March 24, Kyoto March 26)
normal <- as.Date(paste0(fc$season, ifelse(fc$city == "Tokyo", ifelse(fc$season <= 2020, "-03-26", "-03-24"),
                                                                    ifelse(fc$season <= 2020, "-03-28", "-03-26"))))
forecast_errors <- data.frame(season = fc$season, city = fc$city, issue = fc$issue, issued = fc$issued, forecast = fc$actual + fc$error, actual = fc$actual,
                              error = fc$error, from_normal = as.integer(fc$actual - normal), stringsAsFactors = FALSE)
rownames(forecast_errors) <- NULL

# the same reports: the first forecast's average miss over the weather agency's sample trees, by season
forecast_first_miss <- utils::read.csv(strip.white = TRUE, text = "
season, issued,     miss
2019,   2019-01-10, 2.6
2020,   2020-01-09, 3.7
2021,   2021-01-14, 9.9
2022,   2022-01-12, 2.2
2023,   2023-01-11, 9.1
2024,   2024-01-10, 5.1
2025,   2025-01-09, 2.1
2026,   2025-12-18, 2.8")
forecast_first_miss$issued <- as.Date(forecast_first_miss$issued)

# our own estimate replayed over the same eight seasons, on dates near the forecaster's issues (needs the package itself)
replay_recent <- do.call(rbind, lapply(c("Tokyo", "Kyoto"), function(ct) {
  r <- blossomsr::replay_fit(blossomsr::fit_two_steps(ct), made_on = c("01-10", "01-24", "02-07", "02-21", "03-07"), from_year = 2019)
  data.frame(city = ct, made = r$made, years = as.integer(r$years), rmse = round(r$rmse, 2), lean = round(r$lean, 2), stringsAsFactors = FALSE)
}))

# the dashboard's parts and what keeps each one fresh (chapter "A Dashboard That Updates Itself")
dashboard_parts <- data.frame(
  part = c("The countdown and the dates ahead", "The published forecast", "The announced opening days", "The weather", "Our own estimate", "The places, their windows and the crowding"),
  comes_from = c("dates written into the page, and today's date", "the forecaster's page", "the weather agency", "a weather service, Open-Meteo", "the model's data file, then the weather service, then fifteen past years", "the project's own tables"),
  changes = c("every day", "every week or two, January to April", "once for each city, in March", "through the day", "every day", "when we revise them"),
  kept_fresh_by = c("the browser's clock", "the scheduled task", "the scheduled task, from March 10", "the page, each time it opens", "the page, each time it opens", "R on my computer"),
  computer_off = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
  stringsAsFactors = FALSE)

# the data repository's history as it stood on 2026-12-26 (github.com/kimbridges/dashboard-data), times in Hawaii
dashboard_commits <- data.frame(
  when = c("2026-12-23 16:59", "2026-12-23 16:59", "2026-12-23 17:19", "2026-12-23 17:20", "2026-12-23 20:51", "2026-12-24 12:27", "2026-12-24 12:29", "2026-12-26 16:17"),
  by = c("R on Kim's computer", "R on Kim's computer", "Claude in the cloud, testing a push", "R on Kim's computer", "the scheduled task", "R on Kim's computer", "R on Kim's computer", "R on Kim's computer"),
  message = c("Initial commit", "First data file for the Cherry Japan dashboard", "Add the update script and README; record a forecast check (cloud push test)", "Refresh from R; keeps the cloud's forecast check", "Record forecast check: JMC 1st forecast (2026-12-17) still newest, no new rows", "Add cherry_dts.json: model settings, ranges, member years and this season's station readings", "README: describe cherry_dts.json", "Places: Maruyama Park and Koishikawa's early trees added (42 rows); varieties source credited to Iijima 2004"),
  stringsAsFactors = FALSE)

# old cherry trees and their ages (chapter "The Cherry Trees"); an age is given where no planting is on record
old_trees <- data.frame(
  name = c("Yamataka Jindai-zakura", "Usuzumi-zakura", "Miharu Takizakura", "Oldest Somei-yoshino, Hirosaki Park", "Gion weeping cherry, Maruyama Park"),
  place = c("Yamanashi", "Gifu", "Fukushima", "Aomori", "Kyoto"),
  kind = c("Edohigan", "Edohigan", "Weeping cherry", "Somei-yoshino", "Weeping cherry"),
  planted = c(NA, NA, NA, 1882L, 1949L),
  age = c(2000L, 1500L, 1000L, NA, NA),
  note = c("held to be 1,800 to 2,000 years old; a national natural monument since 1922", "held to be over 1,500 years old; a national natural monument since 1922", "held to be over 1,000 years old; the largest weeping cherry in Japan; a national natural monument since 1922", "said to be the oldest living Somei-yoshino in Japan", "the second tree on the spot, raised from seed of the first"),
  stringsAsFactors = FALSE)

# Japan's fresh cherries, in metric tons, by marketing year (April to March)
# USDA Foreign Agricultural Service, Japan Stone Fruit Annual, report JA2026-0053 (2026-08-19)
japan_cherry_supply <- data.frame(
  year = c("2024/25", "2025/26", "2026/27"),
  forecast = c(FALSE, FALSE, TRUE),
  production = c(11500L, 11200L, 14000L),
  imports = c(4794L, 4976L, 4200L),
  exports = c(2L, 2L, 3L),
  consumed = c(16292L, 16174L, 18197L),
  stringsAsFactors = FALSE)

# results of the work described in the chapter on working out the dates
steps_taken <- csv("dts_estimate_steps.csv")
chill_tests <- csv("dts_chill_results.csv")
winter_tests <- csv("dts_winter_measure_results.csv")
two_step_fit <- csv("dts_estimate_fit.csv")
replay_tests <- csv("dts_estimate_tests.csv")

# the weather of late March and early April, 1991 to 2026 (chapter "Weather and the Day's Decision")
# Downloaded from the Japan Meteorological Agency's daily tables by cherry_weather.R in the project, which also sorts
# each day into dry, some rain or wet. The agency's Japanese summary of the day (day_text) stays in the project's file.
sw <- csv("jma_spring_weather.csv")
spring_weather <- data.frame(city = sw$city, date = as.Date(sw$date), rain = sw$rain, tmax = sw$tmax, tmin = sw$tmin, gust = sw$gust,
                             sun = sw$sun, daytime = sw$daytime, observer = sw$observer, stringsAsFactors = FALSE)
spring_weather <- spring_weather[order(spring_weather$city, spring_weather$date), ]
rownames(spring_weather) <- NULL

# the cultural cues to look for (chapter "Beyond the Trees"); typed by Claude 2026-12-25 from the chapter's sources
# how: 1 = overt, 2 = in between, 3 = subtle
cultural_cues <- utils::read.csv(strip.white = TRUE, stringsAsFactors = FALSE, text = "
where,              cue,                         how, city,  look_for
On the plate,       Sakura mochi,                1,   Both,  A sweet wrapped in a salted cherry leaf. Tokyo's is a thin crepe. Kansai's is grainy rice.
On the plate,       Blossom-viewing dumplings,   1,   Both,  Dumplings on a skewer at the stalls. A proverb comes from them.
On the plate,       Cherry-blossom tea,          3,   Both,  A salted double blossom opening in hot water. A drink for celebrations.
On the plate,       Fresh cherries,              3,   Both,  Out of season. A box in March would be a hothouse luxury.
In the shop,        Spring-only wrappers,        1,   Both,  Blossom prints on ordinary goods for a few weeks.
In the shop,        Salted leaves and blossoms,  3,   Both,  Sold for cooking. Read the label for where they were grown.
On metal and stone, The 100-yen coin,            2,   Both,  Cherry blossoms on its face since 1967.
On metal and stone, The sample tree,             2,   Tokyo, The Somei-yoshino at Yasukuni Shrine whose first flowers open Tokyo's season.
On metal and stone, Two cities and two cherries, 3,   Both,  Tokyo's flower is the Somei-yoshino. Kyoto Prefecture's is the weeping cherry.
On metal and stone, The blossom as a mark,       3,   Both,  Five notched petals on a crest or a badge or a memorial stone.
In words,           The proverb,                 2,   Both,  Dumplings over flowers. Said of anyone who prefers the food.
In words,           A haiku for Ueno,            3,   Tokyo, A cloud of blossoms and a temple bell. Ueno's bell still rings at six and noon and six.
In words,           A novel's cherries,          3,   Kyoto, The weeping cherries of Heian Shrine in The Makioka Sisters.
In customs,         The ground sheets,           1,   Both,  Sheets laid early to hold a place under the trees.
In customs,         Night viewing,               1,   Kyoto, Lanterns and one lit tree at Maruyama Park.
In customs,         The cherry dances,           1,   Kyoto, The geiko and maiko of Gion dance through April. The last scene is a blossom viewing.
In customs,         The announcement,            2,   Tokyo, An official counts the flowers on one tree and the crowd applauds.
In customs,         New beginnings,              2,   Both,  The school year starts in April. Families pose at the gate under the blossoms.")
cultural_cues$how <- as.integer(cultural_cues$how)

# fresh cherries at Tokyo's Ota wholesale market, Sato Nishiki from Yamagata (Tokyo Metropolitan Central Wholesale Market, weekly reports)
# arrivals = tons a day over all the city's markets; price = the middle negotiated price for one pack, in yen
cherry_market <- utils::read.csv(strip.white = TRUE, stringsAsFactors = FALSE, text = "
from,       to,         arrivals, pack_kg, price
2026-05-01, 2026-05-07, 2,        0.30,    7020
2026-05-08, 2026-05-14, 2,        0.30,    5040
2026-06-05, 2026-06-11, 30,       0.18,    605")
cherry_market$from <- as.Date(cherry_market$from)
cherry_market$to <- as.Date(cherry_market$to)

keep(bloom_dates, forecasts, first_flowering, station_temps, gridded_temps, winter_temps, trip_plans, seasonal_events,
     steps_taken, chill_tests, winter_tests, two_step_fit, replay_tests, viewing_milestones,
     cultivar_dates, place_windows, place_crowding, place_sites, forecast_errors, forecast_first_miss, replay_recent,
     dashboard_parts, dashboard_commits, old_trees, japan_cherry_supply, spring_weather, cultural_cues, cherry_market)
