#' # Project overview
#'
#' **Problem statement.** Road accidents kill more than 150,000 people a year in India.
#' This project analyses official accident statistics for 2017-2019 to answer:
#'
#' 1. How did accidents, injuries and deaths change between 2017 and 2019?
#' 2. Which causes and vehicle types are responsible for most accidents and deaths?
#' 3. Are men and women equally likely to die once a casualty has occurred?
#' 4. Which States/UTs are most dangerous once population is taken into account?
#' 5. Can States/UTs be grouped into meaningful "road-risk profiles" (K-Means)?
#'
#' **Data source.** Ministry of Road Transport & Highways (MoRTH), Government of India,
#' *Road Accidents in India* annual reports 2017, 2018, 2019. Census 2011 for population/area.
#' See `DATA_SOURCE.md` for details and links.
#'
#' **Techniques used.** Data cleaning and validation, descriptive statistics, Pareto analysis,
#' chi-square test, two-proportion test, Wilcoxon signed-rank test, correlation and
#' simple linear regression, K-Means clustering with elbow and silhouette methods, PCA for visualisation.

#' # Setup
#+ setup, message=FALSE, warning=FALSE
# ---- 0. Packages --------------------------------------------------------
# Install any missing packages automatically, then load them.
pkgs <- c("dplyr", "tidyr", "readr", "stringr", "ggplot2", "scales",
          "forcats", "ggrepel", "readxl", "cluster")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs)) install.packages(missing_pkgs)
invisible(lapply(pkgs, library, character.only = TRUE))

# The script expects the working directory to be the project root folder
# (the folder that contains data/, R/ and outputs/).
stopifnot("Set working directory to the project root folder" = dir.exists("data/raw"))
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables",  showWarnings = FALSE, recursive = TRUE)
dir.create("data/cleaned",    showWarnings = FALSE, recursive = TRUE)

options(scipen = 999)          # avoid scientific notation in printed numbers
theme_set(theme_minimal(base_size = 12))
pal <- c("#1F4E79", "#C0392B", "#2E8B57", "#E69F00", "#6C5B7B", "#7F8C8D")

# Helper: show a plot AND save it as PNG in outputs/figures
save_plot <- function(p, name, w = 8, h = 5) {
  ggsave(file.path("outputs/figures", paste0(name, ".png")), p,
         width = w, height = h, dpi = 150, bg = "white")
  print(p)
}

#' # Data collection (raw data)
#' Raw files are kept untouched in `data/raw/`. Every file is a CSV/Excel table taken
#' from MoRTH's annual reports.
#+ load-raw, message=FALSE
cause_raw <- read_csv("data/raw/cause_wise_2017_2019.csv",              show_col_types = FALSE)
mode_raw  <- read_csv("data/raw/mode_of_transport_deaths_2017_2019.csv", show_col_types = FALSE)
pop_raw   <- read_excel("data/raw/state_area_population_census2011.xlsx")

cat("Cause-wise file :", nrow(cause_raw), "rows x", ncol(cause_raw), "cols\n")
cat("Mode-of-transport file:", nrow(mode_raw), "rows x", ncol(mode_raw), "cols\n")
cat("Population file:", nrow(pop_raw), "rows x", ncol(pop_raw), "cols\n")
glimpse(cause_raw)

#' # Data cleaning and validation
#'
#' ## Cause-wise accidents (national, by year)
#' Steps: rename awkward column names -> trim hidden spaces -> check missing values and
#' duplicates -> create short labels -> derive totals and severity -> verify the
#' "percentage share" column that came with the file.
#+ clean-cause
cat("Missing values:", sum(is.na(cause_raw)), "| Duplicate rows:", sum(duplicated(cause_raw)), "\n")

cause <- cause_raw %>%
  rename(cause_id = Cause_ID, cause = Cause, year = Year, cases = `No. of Cases`,
         inj_male = `Persons Injured - Male`, inj_female = `Persons Injured - Female`,
         inj_trans = `Persons Injured - Transgender`,
         died_male = `Persons Died - Male`, died_female = `Persons Died - Female`,
         died_trans = `Persons Died - Transgender`,
         share_reported = `Percentage Share (Cases)`) %>%
  mutate(
    cause = str_squish(cause),
    cause_short = recode(cause_id,
      CAU1 = "Careless driving / overtaking", CAU2 = "Over-speeding",
      CAU3 = "Drunk / drugged driving",       CAU4 = "Driver fatigue",
      CAU5 = "Vehicle mechanical defect",     CAU6 = "Animal crossing",
      CAU7 = "Poor visibility (weather)",     CAU8 = "Other weather conditions",
      CAU9 = "Poor road infrastructure",      CAU10 = "Parking on road shoulder",
      CAU11 = "Cause not known",              CAU12 = "Other causes",
      CAU13 = "Unmanned rail crossing"),
    year     = as.integer(year),
    injured  = inj_male + inj_female + inj_trans,
    died     = died_male + died_female + died_trans
  ) %>%
  group_by(year) %>%
  mutate(share_computed = round(100 * cases / sum(cases), 1)) %>%
  ungroup() %>%
  mutate(deaths_per_100_cases = round(100 * died / cases, 1))

# Validation 1: does the share we compute match the share given in the file?
cat("Max difference between reported and recomputed % share:",
    max(abs(cause$share_reported - cause$share_computed)), "percentage points\n")
# Validation 2: any negative numbers?
cat("Negative values:", sum(cause %>% select(cases, injured, died) < 0), "\n")

#' ## Deaths by mode of transport
#+ clean-mode
mode <- mode_raw %>%
  rename(mode_id = `Mode of Transport_Id`, mode = `Mode of Transport`,
         deaths = `Total Persons Died`, year = Year) %>%
  mutate(mode = str_squish(mode),                 # file has trailing spaces e.g. "Bus "
         year = as.integer(year),
         mode_short = recode(mode_id,
           MOT1 = "Truck/Lorry", MOT2 = "Bus", MOT3 = "SUV/Station wagon", MOT4 = "Car",
           MOT5 = "Jeep", MOT6 = "Tractor", MOT7 = "Three-wheeler/Auto",
           MOT8 = "Two-wheeler", MOT9 = "Other motor vehicles", MOT10 = "Bicycle",
           MOT11 = "Cycle rickshaw", MOT12 = "Animal-drawn", MOT13 = "Pedestrian",
           MOT14 = "Others")) %>%
  arrange(year, mode_id)
cat("Missing values:", sum(is.na(mode)), "| Rows:", nrow(mode), "(14 modes x 3 years = 42)\n")

#' ## State / UT / City deaths by place of occurrence (3 wide files -> 1 tidy table)
#' The three yearly files are "wide" (45 columns such as
#' *Rural Area (Near Residential Area) - Male*). Cleaning steps:
#'
#' * drop the pre-computed *Total / Sub Total* columns and rows (they would be double counted)
#' * reshape to long format (one row = year, area, rural/urban, place, gender, deaths)
#' * extract zone, place and gender from the column name with regular expressions
#' * standardise names that differ between files (e.g. "Delhi (UT)" vs "Delhi")
#+ clean-place
read_place <- function(path, yr) {
  read_csv(path, show_col_types = FALSE) %>%
    rename(category = Category, area = `State/UT/City`) %>%
    filter(!str_detect(category, "Total"), !str_detect(area, "^Total")) %>%
    select(-matches("Sub Total")) %>%
    pivot_longer(-c(category, area), names_to = "col", values_to = "deaths") %>%
    mutate(year   = yr,
           zone   = str_extract(col, "^(Rural|Urban)"),
           place  = str_match(col, "\\((.*)\\) - ")[, 2],
           gender = str_extract(col, "(Male|Female|Transgender)$"),
           place  = if_else(place == "Near Factory", "Near Factory/Industrial Area", place),
           category = recode(category, "Union Territory" = "UT")) %>%
    select(year, category, area, zone, place, gender, deaths)
}

place <- bind_rows(
  read_place("data/raw/state_city_place_deaths_2017.csv", 2017),
  read_place("data/raw/state_city_place_deaths_2018.csv", 2018),
  read_place("data/raw/state_city_place_deaths_2019.csv", 2019)
) %>%
  mutate(area = recode(area, "Delhi (UT)" = "Delhi",
                       "A & N Islands" = "Andaman & Nicobar Islands",
                       "D & N Haveli"  = "Dadra & Nagar Haveli"),
         # Census 2011 population is for undivided Andhra Pradesh, so combine AP + Telangana
         area_harm = if_else(area %in% c("Andhra Pradesh", "Telangana"),
                             "Andhra Pradesh (incl. Telangana)", area))

cat("Missing values:", sum(is.na(place)), "| Rows:", nrow(place), "\n")
place %>% distinct(year, category, area) %>% count(year, category) %>%
  pivot_wider(names_from = category, values_from = n)   # same 29 States, 7 UTs, 53 cities each year
glimpse(place)

#' ## Area and population (Census 2011)
#' Problems found in this file and how they were fixed:
#'
#' * 3 mis-spelt names ("Chhatisgarh", "Telengana", "Uttrakhand") -> corrected
#' * **Telangana row repeats Andhra Pradesh's figures** (same population and area, because the
#'   Census 2011 pre-dates the split) -> merged into one "Andhra Pradesh (incl. Telangana)"
#' * State IDs do not match between files (e.g. STA27 is Uttar Pradesh here but Uttarakhand in the
#'   drunk-driving file) -> all joins are done on **names**, never on IDs
#+ clean-pop
pop_raw %>% filter(`State/UT` %in% c("Andhra Pradesh", "Telengana")) %>%
  select(`State/UT`, `Area in sq. Km.`, Population)       # evidence of the duplication

pop <- pop_raw %>%
  rename(area = `State/UT`, area_sqkm = `Area in sq. Km.`, population = Population,
         female_per_1000_male = `Females per 1,000 Males`,
         literacy_male = `Percentage of Literacy - Male`,
         literacy_female = `Percentage of Literacy - Female`) %>%
  mutate(area = recode(area, "Chhatisgarh" = "Chhattisgarh", "Telengana" = "Telangana",
                       "Uttrakhand" = "Uttarakhand")) %>%
  filter(area != "Telangana") %>%
  mutate(area_harm = if_else(area == "Andhra Pradesh", "Andhra Pradesh (incl. Telangana)", area)) %>%
  select(area_harm, area_sqkm, population, female_per_1000_male, literacy_male, literacy_female)

# Every State/UT in the accident data must have a population record
stopifnot(setequal(unique(place$area_harm[place$category != "City"]), pop$area_harm))
cat("Join check passed: all", nrow(pop), "States/UTs match between accident and population data\n")

#' ## Cross-checking the files against each other (data validation)
#' If the files are reliable, national death totals computed from different files must agree.
#+ validate
recon <- place %>% filter(category != "City") %>% group_by(year) %>%
  summarise(deaths_place_file = sum(deaths), .groups = "drop") %>%
  left_join(cause %>% group_by(year) %>% summarise(deaths_cause_file = sum(died)), by = "year") %>%
  left_join(mode  %>% group_by(year) %>% summarise(deaths_mode_file  = sum(deaths)), by = "year") %>%
  mutate(diff_place_vs_cause_pct = round(100 * (deaths_place_file / deaths_cause_file - 1), 2),
         diff_mode_vs_cause_pct  = round(100 * (deaths_mode_file  / deaths_cause_file - 1), 2))
recon

#' The three files used agree within about 1-2 %, so they are consistent with each other.
#'
#' **Two other files in the same download FAILED this test and were excluded:**
#+ excluded-files, message=FALSE
tw <- read_csv("data/raw/two_wheeler_victims_2017_2019_EXCLUDED.csv", show_col_types = FALSE)
dr <- read_csv("data/raw/drunk_driving_2017_2019_EXCLUDED.csv",       show_col_types = FALSE)

# (a) Two-wheeler victims by state: do the states add up to the national figure?
tw %>% group_by(year = Year) %>% summarise(sum_of_states = sum(`Two Wheeler_Victims`)) %>%
  left_join(mode %>% filter(mode_short == "Two-wheeler") %>% select(year, national_two_wheeler_deaths = deaths),
            by = "year")
# 2019: states add to ~31,000 but the national figure is ~58,700 -> file is incomplete.
# 2017: Uttar Pradesh = 216 but Uttarakhand = 5,699 -> the two rows look swapped (ID mix-up).
tw %>% filter(Year == 2017, `State/UT/City` %in% c("UTTAR PRADESH", "UTTARAKHAND")) %>%
  select(state = `State/UT/City`, two_wheeler_victims = `Two Wheeler_Victims`, Year)

# (b) Drunk-driving by state vs the national "drunk driving" cause
data.frame(year = 2017:2019, sum_of_states = colSums(dr[, 3:5]),
           national_cause_file = cause %>% filter(cause_id == "CAU3") %>% arrange(year) %>% pull(cases),
           row.names = NULL)
# Different definition/totals and unexplained jumps (Punjab 129 -> 1,290; Andhra Pradesh 2,064 -> 127).

#' **Decision:** keep only files that reconcile (cause-wise, mode-of-transport, place-of-occurrence,
#' population). Excluding unreliable data is a legitimate cleaning decision and is documented here.
#'
#' ## Save the cleaned data
#+ save-clean
write_csv(cause, "data/cleaned/cause_clean.csv")
write_csv(mode,  "data/cleaned/mode_clean.csv")
write_csv(place, "data/cleaned/place_state_city_long_clean.csv")
write_csv(pop,   "data/cleaned/population_area_clean.csv")
write_csv(recon, "outputs/tables/validation_reconciliation.csv")

#' # Exploratory analysis and results
#'
#' ## National trend 2017-2019
#+ trend, fig.width=9, fig.height=4.5
national <- cause %>% group_by(year) %>%
  summarise(accidents = sum(cases), injured = sum(injured), killed = sum(died), .groups = "drop") %>%
  mutate(deaths_per_100_accidents = round(100 * killed / accidents, 1),
         pct_change_accidents = round(100 * (accidents / first(accidents) - 1), 1),
         pct_change_killed    = round(100 * (killed / first(killed) - 1), 1))
national
write_csv(national, "outputs/tables/national_summary.csv")

p <- national %>% select(year, accidents, injured, killed) %>%
  pivot_longer(-year, names_to = "measure", values_to = "n") %>%
  mutate(measure = factor(measure, c("accidents", "injured", "killed"),
                          c("Accidents", "Persons injured", "Persons killed"))) %>%
  ggplot(aes(factor(year), n, fill = measure)) +
  geom_col(show.legend = FALSE, width = 0.7) +
  geom_text(aes(label = comma(n)), vjust = -0.4, size = 3) +
  facet_wrap(~measure, scales = "free_y") +
  scale_fill_manual(values = pal[c(1, 4, 2)]) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Accidents fell slightly, but deaths kept rising",
       x = NULL, y = NULL, caption = "Source: MoRTH, Road Accidents in India")
save_plot(p, "01_national_trend", 9, 4.5)

#' **Interpretation.** Between 2017 and 2019 accidents fell by 1.9% and injuries by 3.7%, yet deaths
#' *rose* by 3.1% (150,172 to 154,779). Deaths per 100 accidents therefore climbed from 33.7 to 35.4:
#' accidents became deadlier. The data cannot say whether crashes really became more severe or whether
#' fatal crashes are simply recorded more completely than minor ones.


#' ## Causes of accidents
#' ### Pareto analysis (80/20 rule)
#+ pareto, fig.width=9, fig.height=5.5
cause_tot <- cause %>% group_by(cause_id, cause_short) %>%
  summarise(cases = sum(cases), deaths = sum(died), .groups = "drop") %>%
  arrange(desc(cases)) %>%
  mutate(pct = 100 * cases / sum(cases), cum_pct = cumsum(pct),
         deaths_per_100_cases = round(100 * deaths / cases, 1),
         cause_short = fct_inorder(cause_short))
cause_tot
write_csv(cause_tot, "outputs/tables/cause_summary.csv")

mx <- max(cause_tot$cases)
p <- ggplot(cause_tot, aes(cause_short, cases)) +
  geom_col(fill = pal[1]) +
  geom_line(aes(y = cum_pct / 100 * mx, group = 1), colour = pal[2], linewidth = 1) +
  geom_point(aes(y = cum_pct / 100 * mx), colour = pal[2]) +
  scale_y_continuous(labels = comma, sec.axis = sec_axis(~ . / mx * 100, name = "Cumulative %")) +
  labs(title = "Over-speeding alone causes ~60% of accidents",
       subtitle = "Pareto chart, 2017-2019 combined", x = NULL, y = "Accidents") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))
save_plot(p, "02_cause_pareto", 9, 5.5)

#' **Interpretation.** Over-speeding accounts for 59.4% of accidents and careless driving/overtaking for
#' 24.7%, so two driver-behaviour causes explain 84.1% of all accidents, a classic Pareto (80/20) pattern.
#' Weather, vehicle defects, drunk driving, animals and road infrastructure are each below 2%.
#' Causes are recorded by police at the scene, and "Other" plus "Not known" make up 7.7%.


#' ### Which causes are the deadliest?
#' Severity = persons killed per 100 accidents. Unmanned rail crossings are left out of the chart
#' (fewer than 80 cases a year, so the rate is unstable).
#+ severity, fig.width=8, fig.height=5
p <- cause_tot %>% filter(cause_id != "CAU13") %>%
  mutate(cause_short = fct_reorder(cause_short, deaths_per_100_cases)) %>%
  ggplot(aes(cause_short, deaths_per_100_cases)) +
  geom_col(fill = pal[2]) + coord_flip() +
  geom_text(aes(label = deaths_per_100_cases), hjust = -0.2, size = 3.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Deaths per 100 accidents, by cause (2017-2019)", x = NULL, y = "Persons killed per 100 accidents")
save_plot(p, "03_cause_severity", 8, 5)

#' **Interpretation.** *Most frequent does not mean most deadly.* Over-speeding has the lowest fatality
#' rate (32 deaths per 100 accidents), while poor visibility (45.9), vehicle defects (45.2), driver fatigue
#' (44.5), animal crossing (43.6) and poor infrastructure (42.5) are about 40% deadlier per accident, though rare.
#' Cutting the *number* of accidents means targeting speeding; cutting *deaths per accident* needs measures
#' such as lighting, vehicle fitness checks and driver-fatigue rules.


#' ### Chi-square test: did the pattern of causes change across years?
#' H0: the distribution of causes is independent of year. Because there are 1.3 million accidents,
#' even tiny changes become "significant", so we also report the effect size (Cramer's V).
#+ chisq
tab <- xtabs(cases ~ cause_short + year, data = cause)
chi <- chisq.test(tab)
cramers_v <- sqrt(unname(chi$statistic) / (sum(tab) * (min(dim(tab)) - 1)))
chi
cat("Cramer's V =", round(cramers_v, 4), "-> effect size is", ifelse(cramers_v < 0.1, "negligible", "noticeable"), "\n")

#' **Interpretation.** The test is "significant" (p < 0.001) only because the sample is huge. Cramer's V is
#' 0.034, a negligible effect: the mix of causes was essentially the same in all three years. The problem is
#' persistent, not shifting.


#' ## Gender and fatality
#' Of all male casualties, what share died? Same for female casualties?
#' (Casualty = injured + killed. The very small transgender counts are excluded from the test.)
#+ gender, fig.width=7, fig.height=4.5
gender_year <- cause %>% group_by(year) %>%
  summarise(Male = sum(died_male) / (sum(died_male) + sum(inj_male)),
            Female = sum(died_female) / (sum(died_female) + sum(inj_female)), .groups = "drop") %>%
  pivot_longer(-year, names_to = "gender", values_to = "fatality_share")
gender_year %>% mutate(fatality_share = percent(fatality_share, 0.1))

p <- ggplot(gender_year, aes(factor(year), fatality_share, fill = gender)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_text(aes(label = percent(fatality_share, 0.1)), position = position_dodge(0.7), vjust = -0.4, size = 3.3) +
  scale_fill_manual(values = pal[c(2, 1)]) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Share of casualties who died, by gender", x = NULL, y = NULL, fill = NULL)
save_plot(p, "04_gender_fatality", 7, 4.5)

g <- cause %>% summarise(across(c(inj_male, inj_female, died_male, died_female), sum))
prop_test <- prop.test(x = c(g$died_male, g$died_female),
                       n = c(g$died_male + g$inj_male, g$died_female + g$inj_female))
prop_test
cat("Male fatality share:",   percent(g$died_male / (g$died_male + g$inj_male), 0.1),
    "| Female:", percent(g$died_female / (g$died_female + g$inj_female), 0.1), "\n")

#' **Interpretation.** 26.5% of male casualties died versus 20.4% of female casualties, a gap of 6.1
#' percentage points (95% CI 5.9 to 6.3, p < 0.001), present in every year. This is an association, not a
#' proven cause; it may reflect men being over-represented among two-wheeler riders and truck occupants,
#' or differences in how injuries are recorded.


#' ## Mode of transport
#+ mode, fig.width=9, fig.height=5
mode_wide <- mode %>% select(year, mode_short, deaths) %>%
  pivot_wider(names_from = year, values_from = deaths, names_prefix = "y") %>%
  mutate(share_2019_pct = round(100 * y2019 / sum(y2019), 1),
         change_17_19_pct = round(100 * (y2019 / y2017 - 1), 1)) %>%
  arrange(desc(y2019))
mode_wide
write_csv(mode_wide, "outputs/tables/mode_summary.csv")

p <- mode_wide %>% mutate(mode_short = fct_reorder(mode_short, y2019)) %>%
  ggplot(aes(mode_short, y2019)) + geom_col(fill = pal[1]) + coord_flip() +
  geom_text(aes(label = paste0(comma(y2019), "  (", share_2019_pct, "%)")), hjust = -0.05, size = 3.2) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.3))) +
  labs(title = "Deaths by victim's mode of transport, 2019", x = NULL, y = "Persons killed")
save_plot(p, "05_mode_deaths_2019", 9, 5)

#+ mode-change, fig.width=9, fig.height=5
p <- mode_wide %>% filter(y2017 > 1000) %>%
  mutate(mode_short = fct_reorder(mode_short, change_17_19_pct),
         rising = change_17_19_pct > 0,
         label_pos = if_else(rising, -0.2, 1.2)) %>%          # label outside the bar end
  ggplot(aes(mode_short, change_17_19_pct, fill = rising)) +
  geom_col(show.legend = FALSE) + coord_flip() +
  geom_text(aes(label = paste0(change_17_19_pct, "%"), hjust = label_pos), size = 3.3) +
  scale_fill_manual(values = c(`TRUE` = pal[2], `FALSE` = pal[3])) +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(title = "Change in deaths 2017 to 2019 (modes with > 1,000 deaths)", x = NULL, y = "% change")
save_plot(p, "06_mode_change", 9, 5)

#' **Interpretation.** Two-wheeler riders are 38.0% of all deaths in 2019 (58,747, up 12.2%) and
#' pedestrian deaths grew fastest (+38.1% to 11,961). Together with cyclists, these *vulnerable road users*
#' made up 47.0% of deaths in 2019, up from 41.8% in 2017. Deaths of truck, bus and jeep occupants fell
#' by 10-28%. These are counts, not rates: they are not adjusted for how many vehicles or walkers exist.


#' ## State / UT analysis
#' Combine the three years, convert to an **average yearly** number of deaths per State/UT and
#' add population (Census 2011) to get a fair *rate per lakh population*.
#' Cities are analysed separately later because city figures are already inside State totals.
#+ state-table
state_year <- place %>% filter(category != "City") %>%
  group_by(year, area_harm) %>%
  summarise(rural  = sum(deaths[zone == "Rural"]),      # compute these BEFORE 'deaths' is redefined
            female = sum(deaths[gender == "Female"]),
            deaths = sum(deaths), .groups = "drop")

state <- state_year %>% group_by(area_harm) %>%
  summarise(avg_deaths = mean(deaths), avg_rural = mean(rural), avg_female = mean(female), .groups = "drop") %>%
  mutate(avg_urban = avg_deaths - avg_rural) %>%
  left_join(pop, by = "area_harm") %>%
  mutate(deaths_per_lakh   = avg_deaths / population * 100000,
         rural_share_pct   = 100 * avg_rural / avg_deaths,
         female_share_pct  = 100 * avg_female / avg_deaths,
         deaths_per_1000km2 = avg_deaths / area_sqkm * 1000)
state %>% arrange(desc(deaths_per_lakh)) %>%
  select(area_harm, avg_deaths, population, deaths_per_lakh, rural_share_pct, female_share_pct) %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))

#' ### Absolute deaths vs deaths per lakh population
#+ state-top, fig.width=9, fig.height=4.8
p1 <- state %>% slice_max(avg_deaths, n = 10) %>%
  mutate(area_harm = fct_reorder(area_harm, avg_deaths)) %>%
  ggplot(aes(area_harm, avg_deaths)) + geom_col(fill = pal[1]) + coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(title = "Top 10 by average yearly deaths", x = NULL, y = "Deaths per year")
save_plot(p1, "07a_top10_states_absolute", 7, 4.5)

p2 <- state %>% slice_max(deaths_per_lakh, n = 10) %>%
  mutate(area_harm = fct_reorder(area_harm, deaths_per_lakh)) %>%
  ggplot(aes(area_harm, deaths_per_lakh)) + geom_col(fill = pal[2]) + coord_flip() +
  labs(title = "Top 10 by deaths per lakh population", x = NULL, y = "Deaths per 100,000 people per year")
save_plot(p2, "07b_top10_states_rate", 7, 4.5)

#' **Interpretation.** Ranking by absolute deaths is misleading. Uttar Pradesh has the most deaths
#' (22,196 a year) mainly because it is the most populous State, yet its rate (11.1 per lakh) is below the
#' all-India average of 12.6. Per lakh population, Haryana (21.3), Goa (20.5) and Tamil Nadu (18.0) are the
#' most dangerous, and Nagaland (1.7) the safest. Population is from Census 2011, so rates are slightly overstated.


#' ### Rural vs urban deaths (paired Wilcoxon signed-rank test)
#' Each State/UT contributes a pair (rural deaths, urban deaths). The Wilcoxon test is used instead of a
#' paired t-test because deaths are strongly right-skewed (a few huge States).
#+ rural-urban
zone_tot <- place %>% filter(category != "City") %>% group_by(zone) %>%
  summarise(deaths_3yr = sum(deaths), .groups = "drop") %>% mutate(share_pct = round(100 * deaths_3yr / sum(deaths_3yr), 1))
zone_tot
wilcox.test(state$avg_rural, state$avg_urban, paired = TRUE, exact = FALSE)

#' **Interpretation.** 62.9% of deaths occur in rural areas versus 37.1% in urban areas, and rural deaths
#' exceed urban deaths in the State/UT pairs (V = 589, p < 0.001). Plausible reasons (not tested here) are
#' fast highway traffic and slower emergency response.


#' ### Where on the road do people die? (place of occurrence)
#+ place, fig.width=9, fig.height=5
place_tot <- place %>% filter(category != "City") %>% group_by(zone, place) %>%
  summarise(deaths = sum(deaths), .groups = "drop") %>% arrange(desc(deaths))
place_tot
write_csv(place_tot, "outputs/tables/place_of_occurrence_summary.csv")
p <- place_tot %>% filter(place != "Others") %>%
  mutate(place = str_wrap(place, 28)) %>%
  ggplot(aes(fct_reorder(place, deaths), deaths, fill = zone)) +
  geom_col(position = "dodge") + coord_flip() +
  scale_fill_manual(values = pal[c(3, 1)]) + scale_y_continuous(labels = comma) +
  labs(title = "Deaths by place of occurrence (2017-2019, 'Others' omitted)", x = NULL, y = "Persons killed", fill = NULL)
save_plot(p, "08_place_of_occurrence", 9, 5)

#' **Interpretation.** Among named places, "near residential area" is largest (143,048 deaths, 31.3%
#' of all), so many deaths happen close to where people live. However, 42.7% of deaths fall in "Others",
#' so place information is only partly informative.


#' ## Correlation and regression: does population explain deaths?
#+ regression, fig.width=8, fig.height=5.5
state <- state %>% mutate(pop_million = population / 1e6)
cor_p <- cor.test(state$pop_million, state$avg_deaths)                       # Pearson
cor_s <- cor.test(state$pop_million, state$avg_deaths, method = "spearman", exact = FALSE)
cat("Pearson r =", round(cor_p$estimate, 3), "(p =", signif(cor_p$p.value, 3), ")\n")
cat("Spearman rho =", round(cor_s$estimate, 3), "(p =", signif(cor_s$p.value, 3), ")\n")

fit <- lm(avg_deaths ~ pop_million, data = state)
summary(fit)
state$resid_std <- rstandard(fit)

p <- ggplot(state, aes(pop_million, avg_deaths)) +
  geom_point(colour = pal[1], size = 2.5) +
  geom_smooth(method = "lm", se = TRUE, colour = pal[2], fill = pal[2], alpha = 0.15) +
  geom_text_repel(data = filter(state, abs(resid_std) > 1.5 | pop_million > 100),
                  aes(label = area_harm), size = 3.2) +
  labs(title = "Population explains most, not all, of the variation in road deaths",
       subtitle = paste0("R-squared = ", round(summary(fit)$r.squared, 2),
                         "; roughly ", round(coef(fit)[2]), " extra deaths per year for every extra 1 million people"),
       x = "Population, Census 2011 (millions)", y = "Average yearly deaths")
save_plot(p, "09_population_vs_deaths", 8, 5.5)

#' States far above the line (standardised residual > 1.5) have more deaths than their population
#' alone predicts; those far below have fewer.
#+ residuals
state %>% filter(abs(resid_std) > 1.5) %>% select(area_harm, avg_deaths, pop_million, resid_std) %>%
  mutate(across(where(is.numeric), ~ round(.x, 1))) %>% arrange(desc(resid_std))

#' **Interpretation.** Population alone explains 87% of the variation in State deaths (Pearson r = 0.93,
#' Spearman rho = 0.96). Each extra million people is associated with about 115 more deaths a year (p < 0.001);
#' the intercept is not significant. Andhra Pradesh incl. Telangana, Tamil Nadu and Karnataka have more deaths
#' than their population predicts; **Bihar and West Bengal have far fewer**. That could mean genuinely lower
#' risk or under-reporting; this data cannot distinguish the two. Caveats: only 35 points, and Uttar Pradesh is a
#' high-leverage point that pulls the line.


#' # K-Means clustering of States/UTs
#' **Goal:** group the States/UTs into risk profiles.
#'
#' **Outlier rule:** four tiny UTs with fewer than 0.5 million people (Lakshadweep, Daman & Diu,
#' Dadra & Nagar Haveli, Andaman & Nicobar) are left out of the clustering. With only a handful of deaths
#' a year their "rate per lakh" jumps around by chance, and in a trial run K-Means wasted a whole
#' cluster on Lakshadweep alone. The remaining 31 States/UTs are clustered.
#'
#' **Features (4):** deaths per lakh population, % of deaths in rural areas, % of deaths that are
#' female, and log10 of deaths per 1,000 km2 (log because tiny UTs such as Chandigarh are extreme).
#' **All features are standardised (z-scores)** because K-Means uses distances and would otherwise be
#' dominated by the largest-scaled variable.
#+ kmeans-prep
excluded <- state %>% filter(population < 500000) %>% pull(area_harm)
cat("Excluded from clustering (population < 0.5 million):", paste(excluded, collapse = ", "), "\n")
feat <- state %>% filter(population >= 500000) %>%
  mutate(log_density = log10(deaths_per_1000km2 + 1)) %>%
  select(area_harm, deaths_per_lakh, rural_share_pct, female_share_pct, log_density)
X <- feat %>% select(-area_harm) %>% scale()
rownames(X) <- feat$area_harm

#' ## Choosing k: elbow and silhouette
#+ kmeans-k, fig.width=9, fig.height=4
set.seed(123)
k_range <- 2:8
wss <- sapply(k_range, function(k) kmeans(X, centers = k, nstart = 25)$tot.withinss)
sil <- sapply(k_range, function(k) {
  km <- kmeans(X, centers = k, nstart = 25)
  mean(silhouette(km$cluster, dist(X))[, 3])
})
k_tbl <- data.frame(k = k_range, wss = wss, avg_silhouette = round(sil, 3))
k_tbl
p <- k_tbl %>% pivot_longer(-k) %>%
  mutate(name = recode(name, wss = "Elbow method: total within-cluster SS",
                       avg_silhouette = "Average silhouette width (higher = better)")) %>%
  ggplot(aes(k, value)) + geom_line(colour = pal[1]) + geom_point(colour = pal[1], size = 2) +
  facet_wrap(~name, scales = "free_y") + scale_x_continuous(breaks = k_range) +
  labs(title = "Selecting the number of clusters", x = "k", y = NULL)
save_plot(p, "10_choose_k", 9, 4)

#' ## Final model
#+ kmeans-final
k_final <- 3   # silhouette is highest at k = 3 (0.349) and the elbow bends at k = 3
stopifnot(k_tbl$k[which.max(k_tbl$avg_silhouette)] == k_final)   # safety check: 3 really is the best k
cat("Chosen k =", k_final, "\n")
set.seed(123)
km <- kmeans(X, centers = k_final, nstart = 50)
# K-Means numbers its clusters arbitrarily, so give them meaningful names from their average profile
means <- feat %>% mutate(c = km$cluster) %>% group_by(c) %>%
  summarise(rate = mean(deaths_per_lakh), rural = mean(rural_share_pct), .groups = "drop")
urban_c <- means$c[which.min(means$rural)]                       # least rural = urban UTs
rest    <- means %>% filter(c != urban_c)
high_c  <- rest$c[which.max(rest$rate)]                          # of the rest, highest death rate
cluster_label <- case_when(km$cluster == urban_c ~ "A: Urban UTs",
                           km$cluster == high_c  ~ "B: High-rate States",
                           TRUE                  ~ "C: Lower-rate States")
cl <- feat %>% mutate(cluster = factor(cluster_label)) %>% select(area_harm, cluster)
state <- state %>% left_join(cl, by = "area_harm") %>%
  mutate(cluster = fct_na_value_to_level(cluster, level = "not clustered"))
cat("Cluster sizes:", km$size, "| Between-SS / Total-SS =",
    round(100 * km$betweenss / km$totss, 1), "%\n")

profile <- state %>% filter(cluster != "not clustered") %>% group_by(cluster) %>%
  summarise(n_areas = n(), deaths_per_lakh = mean(deaths_per_lakh), rural_share_pct = mean(rural_share_pct),
            female_share_pct = mean(female_share_pct), deaths_per_1000km2 = mean(deaths_per_1000km2),
            avg_yearly_deaths = mean(avg_deaths), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))
profile
state %>% arrange(cluster, desc(deaths_per_lakh)) %>%
  group_by(cluster) %>% summarise(members = paste(area_harm, collapse = ", "), .groups = "drop") %>%
  print(width = Inf)

#' **Interpretation of the clusters.**
#'
#' * **A: Urban UTs (Delhi, Chandigarh)** - only 7.5% of deaths are rural, a moderate rate of 9.9 per lakh.
#' * **B: High-rate States (17)** - 15.5 deaths per lakh, 65.5% rural: Haryana, Goa, Tamil Nadu, Karnataka,
#'   Andhra Pradesh, Madhya Pradesh, Rajasthan and others, including large States such as Maharashtra and Uttar Pradesh.
#' * **C: Lower-rate States (12)** - 7.0 per lakh: the North-East, hill States (Uttarakhand, J&K), Bihar and West Bengal
#'   (whose low rate may partly reflect under-reporting).
#'
#' The model captures 56.5% of the total variation (between-SS / total-SS), and k = 3 has the best
#' silhouette score (0.349). Clusters are a descriptive grouping, not a statement of cause.


#' ## Visualising clusters with PCA
#' PCA compresses the 4 features into 2 axes so the clusters can be drawn on a flat plot.
#+ kmeans-plot, fig.width=9, fig.height=6
pca <- prcomp(X)
var_expl <- round(100 * summary(pca)$importance[2, 1:2], 1)
pc <- data.frame(pca$x[, 1:2], area = rownames(X), cluster = factor(cluster_label))
p <- ggplot(pc, aes(PC1, PC2, colour = cluster)) +
  geom_point(size = 3) + geom_text_repel(aes(label = area), size = 3, max.overlaps = 30, show.legend = FALSE) +
  scale_colour_manual(values = pal[c(3, 2, 1)]) +
  labs(title = paste0("K-Means clusters of States/UTs (k = ", k_final, ")"),
       subtitle = paste0("PC1 explains ", var_expl[1], "% and PC2 ", var_expl[2], "% of the variance"),
       x = paste0("PC1 (", var_expl[1], "%)"), y = paste0("PC2 (", var_expl[2], "%)"), colour = NULL)
save_plot(p, "11_kmeans_clusters", 9, 6)
write_csv(state %>% select(-resid_std), "outputs/tables/state_summary_with_clusters.csv")
write_csv(profile, "outputs/tables/cluster_profiles.csv")

#' # City analysis (53 cities)
#+ city, fig.width=8, fig.height=5
city <- place %>% filter(category == "City") %>% group_by(year, area) %>%
  summarise(deaths = sum(deaths), .groups = "drop") %>%
  group_by(area) %>% summarise(avg_deaths = mean(deaths), .groups = "drop")
p <- city %>% slice_max(avg_deaths, n = 10) %>% mutate(area = fct_reorder(area, avg_deaths)) %>%
  ggplot(aes(area, avg_deaths)) + geom_col(fill = pal[4]) + coord_flip() +
  geom_text(aes(label = round(avg_deaths)), hjust = -0.2, size = 3.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Top 10 cities by average yearly road deaths (2017-2019)", x = NULL, y = "Persons killed per year")
save_plot(p, "12_top_cities", 8, 5)

#' **Interpretation.** Delhi (City) has the most road deaths (about 1,417 a year), followed by Chennai (1,270),
#' Jaipur (742), Bengaluru (699) and Kanpur (599). These are absolute counts and large cities naturally rank high.

write_csv(city %>% arrange(desc(avg_deaths)), "outputs/tables/city_summary.csv")

#' # Key findings
#'
#' 1. **Deaths rose (+3.1%) while accidents fell (-1.9%)**: severity increased from 33.7 to 35.4 deaths per 100 accidents.
#' 2. **Over-speeding + careless driving = 84% of accidents**, but rarer causes such as poor visibility, vehicle defects
#'    and fatigue are deadlier per accident.
#' 3. **Vulnerable road users** (two-wheeler riders, pedestrians, cyclists) are 47% of deaths; pedestrian deaths rose 38%.
#' 4. **Men are more likely to die than women once involved in a casualty** (26.5% vs 20.4%).
#' 5. **Rural roads are deadlier** (62.9% of deaths).
#' 6. Population explains 87% of State deaths, but **Haryana, Goa and Tamil Nadu have the highest per-capita risk**.
#' 7. K-Means finds **three risk profiles**: urban UTs, high-rate States, lower-rate States.
#'
#' # Limitations
#'
#' * Only three years (2017-2019), so no long-term trend or forecasting is possible.
#' * Figures are as recorded by police; totals are internally consistent but do not exactly match MoRTH's headline
#'   numbers (for example 154,779 deaths here for 2019 versus 151,113 in MoRTH's 2019 report summary).
#' * Population is from Census 2011, not 2017-19; Andhra Pradesh and Telangana were merged for this reason.
#' * Two source files (two-wheeler victims by State, drunk driving by State) were excluded after failing validation.
#' * Results are associations; nothing here proves causation.
#'
#' # Conclusion and future scope
#' Road deaths in India are persistent, concentrated in rural areas and among vulnerable road users, and driven
#' mainly by driver behaviour. Future work: add later years for time-series forecasting, use vehicle registrations
#' or road length as exposure measures, and model severity with logistic regression on accident-level data.

#' # Session information
#+ session
sessionInfo()
