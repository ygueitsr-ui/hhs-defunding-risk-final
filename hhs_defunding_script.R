# hhs_defunding_script
#
# Project: Quantifying Defunding Risk Across HHS Grant Programs
#
# In this script I build a three-tier scale that shows how large each HHS grant
# program's yearly funding cut was, and then I test the scale against the grants
# that HHS terminated in 2025. The script has four parts.
#
# Part A (parts 0 to 14) reads the yearly TAGGS files for FY2013 to FY2025. I
# measure what a normal funding cut looked like in FY2014 to FY2019, and then I
# sort every program-year into Category 1 (Normal), Category 2 (Moderate), or
# Category 3 (Severe).
#
# Part B (part 15) finds the program number (the Assistance Listing Number, or
# ALN) of every terminated grant. The terminated grants file only has award
# numbers (FAINs), so I look each one up in the USAspending award files.
#
# Part C (parts 16 and 17) asks whether the programs with terminated grants were
# flagged by my tiers, or whether the cuts are hidden inside programs whose
# yearly totals look normal.
#
# Part D (parts 18 and 19) draws the summary charts and tables of the terminated
# grants: their timing, how they were ended, and who received them.
#
# Files that I need before I run the script:
#   data/TAGGS/taggs_2013.csv to taggs_2025.csv (the TAGGS summary reports)
#   data/terminated/hhs_terminated_grants.csv (the terminated grants file)
#   data/usaspending/ with the unzipped FY2023 to FY2026 HHS assistance files
#
# I run the whole script from top to bottom. It takes a few minutes, mostly
# because the USAspending files in part 15 are large.


# PART A: THE TAGGS ANALYSIS
# part 0: load packages and choose my settings

# Here I turn on the packages that I need. The tidyverse gives me tools for
# reading, cleaning, summarizing, and plotting data. The janitor package gives me
# clean_names(), which tidies up column names, and the fs package gives me simple
# tools for working with files.
library(tidyverse)
library(janitor)
library(fs)

# Here I tell R to show every row and every column of a table when I look at it,
# instead of cutting the table off after ten rows.
options(tibble.print_max = Inf, tibble.width = Inf)

# This is the folder that holds my TAGGS files.
data_dir<-'data/TAGGS'

# These are the fiscal years that I use to define a normal year. I compare each
# year with the year before it, so 2014 means the change from FY2013 to FY2014. I
# stop at 2019 so that the COVID funding surge that began in 2020 does not
# distort what normal looks like.
baseline_years<-2014:2019

# These are the recent years that I test against the baseline.
recent_years<-2024:2025

# This is the last fiscal year of data that I have.
last_fy<-2025

# Here I set the smallest program that I include in a percentage change. A program
# must have received at least this much in the prior year, because a tiny program
# can show a huge percentage change from a very small dollar change.
min_base_amt<-1e6

# This is my surge ratio cutoff. If a program's prior-year funding was at least
# this many times its typical pre-COVID level, I call its drop a wind-down of
# surge funding. This is a judgment call, so part 10 also tests other values.
surge_cutoff<-2

# Here I list the Assistance Listing Numbers of the mandatory programs that I
# remove: 93778 is Medicaid, 93767 is the Children's Health Insurance Program,
# 93773 is Medicare Hospital Insurance, and 93774 is Medicare Supplementary
# Medical Insurance.
exclude_alns<-c('93778', '93767', '93773', '93774')

# This is a safety net. I also remove any program whose name matches one of these
# words, even if its ALN is not in the list above.
exclude_title_regex<-"Medicaid|Medicare|Children's Health Insurance"

# Here I store the names of the three tiers once, so that I do not mistype them
# later.
tier1<-'Category 1: Normal'
tier2<-'Category 2: Moderate'
tier3<-'Category 3: Severe'

# Here I store a color palette that stays readable for people with visual impairments.
# These colors come from the Okabe-Ito palette, and I use them in every chart below. I
# also vary the shapes and line types, so the charts do not depend on color alone.
cb_blue<-'#0072B2'
cb_orange<-'#E69F00'
cb_vermillion<-'#D55E00'
cb_sky<-'#56B4E9'
cb_light<-'#CFE3F2'

# Here I store the source note that I place at the bottom of every chart, so that each
# chart can be understood on its own.
source_note<-'Source: HHS TAGGS, Assistance Listings Summary Report, FY2013 to FY2025. Mandatory programs (Medicaid, Medicare, and CHIP) are excluded.'

# Here I define one chart theme that I reuse for every chart, so that all of my charts
# share the same fonts, bold titles, light grid lines, and left-aligned text.
theme_report<-function() {
  theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = 'bold', size = 17),
          plot.subtitle = element_text(color = 'grey30', margin = margin(b = 10)),
          plot.caption = element_text(color = 'grey40', size = 10, hjust = 0),
          plot.title.position = 'plot',
          plot.caption.position = 'plot',
          panel.grid.minor = element_blank(),
          axis.title = element_text(color = 'grey20'),
          legend.position = 'bottom')
}

# These two lines create the folders where I save my results.
dir_create('output')
dir_create('data/clean')

# part 1: read all the yearly files and stack them together

# Here I make a list of every TAGGS file in the data folder.
files<-dir_ls(data_dir, regexp = '(?i)taggs_\\d{4}\\.csv$')

# Here I stop the script with an error if no files were found.
stopifnot(length(files) > 0)

# Here I define a function that reads one file.
read_taggs<-function(path) {

  # The TAGGS files do not have a fiscal year column, so I take the year from the
  # file name. For example, "taggs_2019.csv" gives me 2019.
  fy<-as.integer(str_extract(path_file(path), '\\d{4}'))

  # I read every column as text on purpose, so that R does not change an ALN like
  # "9300R" or misread a dollar amount. Then clean_names() turns names like "CAN
  # Award Amount" into "can_award_amount", and mutate() adds a column that records
  # which fiscal year the rows come from.
  read_csv(path, col_types = cols(.default = col_character()))|>
    clean_names()|>
    mutate(fiscal_year = fy)
}

# Here I apply the function to every file and stack the results into one table.
raw<-map_dfr(files, read_taggs)

# Here I check which fiscal years were loaded.
sort(unique(raw$fiscal_year))

# part 2: turn the dollar amounts into real numbers

# Here I define a function that converts text like "$1,234" into the number 1234.
# It converts "-$1,234" and "($1,234)" into negative numbers. A negative amount
# means that more money was taken back (de-obligated) than was newly awarded that
# year.
clean_money<-function(x) {

  # First I check whether the text contains a minus sign or an opening parenthesis.
  negative<-str_detect(x, '-|\\(')

  # Then I remove everything except digits and the decimal point, and I turn what
  # is left into a number. I do this myself because the readr function
  # parse_number() can fail on text like "-$5,316,829".
  value<-suppressWarnings(as.numeric(str_remove_all(x, '[^0-9.]')))

  # Finally I flip the sign of the amounts that were negative in the original text.
  if_else(negative, -value, value)
}

# This is a quick self-test. If my function is broken, the script stops here.
stopifnot(clean_money('-$5,316,829') == -5316829,
          clean_money('$1,664,848') == 1664848,
          clean_money('($2,000)') == -2000,
          clean_money('$0') == 0)

# Here I create a clean ALN column and a clean numeric amount column. I remove
# extra spaces around each ALN, and I keep it as text because some ALNs contain
# letters. Then I drop the rows that are missing an ALN or a readable amount.
taggs_all<-raw|>
  mutate(aln = str_trim(aln),
         amount = clean_money(can_award_amount))|>
  filter(!is.na(aln), !is.na(amount))

# Here I report how many rows I started with, how many I lost, and how many
# amounts are negative (net de-obligations).
tibble(rows_in_raw_files = nrow(raw),
       rows_dropped = nrow(raw) - nrow(taggs_all),
       rows_with_negative_amount = sum(taggs_all$amount < 0))

# part 3: remove the mandatory programs

# Here I keep only the rows that are not in my exclusion list and whose names do
# not match my exclusion words.
taggs<-taggs_all|>
  filter(!aln %in% exclude_alns,
         !str_detect(assistance_listing, regex(exclude_title_regex, ignore_case = TRUE)))

# Here I check how many rows I removed as mandatory programs.
nrow(taggs_all) - nrow(taggs)

# part 4: quick checks on the cleaned data

# Here I count the rows in each fiscal year.
taggs|>
  count(fiscal_year)

# Here I add up the total dollars in each year, in billions. I look for sudden
# jumps, and I expect FY2020 and FY2021 to be high because of COVID relief funding.
taggs|>
  group_by(fiscal_year)|>
  summarise(total_billions = sum(amount) / 1e9)

# part 5: build one row per program per year

# Here I identify a program by its operating division (OPDIV) plus its ALN, and I
# add up any duplicate rows, so that each program has one dollar total per year.
program_year<-taggs|>
  group_by(opdiv, aln, fiscal_year)|>
  summarise(amount = sum(amount),
            awards = sum(parse_number(number_of_awards), na.rm = TRUE),
            award_actions = sum(parse_number(number_of_award_actions), na.rm = TRUE),
            title = first(assistance_listing),
            .groups = 'drop')

# Here I fill in the missing years. If a program appears in 2015 and 2016 but has
# no row in 2017, I record $0 for 2017. This means that a program that
# disappears counts as a 100% cut.
#
# The steps below do the following:
#   complete() creates a row for every year from the program's first year through
#   the last year of data, and fills the new rows with zeros.
#   fill() copies the program name into the new rows, which have no name.
#   arrange() puts each program's years in order, so that "previous year" is right.
#   mutate() looks up last year's dollar amount, and then calculates the percent
#   change from last year to this year. A value of -0.25 means that the program
#   lost 25% of its funding. I only calculate it when last year's amount was
#   positive.
panel<-program_year|>
  group_by(opdiv, aln)|>
  complete(fiscal_year = full_seq(c(min(fiscal_year), last_fy), 1),
           fill = list(amount = 0, awards = 0, award_actions = 0))|>
  fill(title, .direction = 'downup')|>
  arrange(fiscal_year, .by_group = TRUE)|>
  mutate(prev_amount = lag(amount),
         pct_change = if_else(prev_amount > 0, (amount - prev_amount) / prev_amount, NA_real_))|>
  ungroup()

# part 6: label what kind of change happened each year

# Here I give each program-year one of these labels:
#   net_deobligation means that the net amount for the year was below zero.
#   gap means that funding fell to $0 but came back within two years.
#   exit means that funding fell to $0 and did not come back within two years.
#   partial_cut means that funding fell, but not to zero.
#   no_cut means that funding did not fall.
# For FY2024 and FY2025, an "exit" may only be a gap, because I cannot see the
# following years yet. The columns next1 and next2 hold the program's funding one
# and two years later, which is how I tell a gap from an exit.
panel2<-panel|>
  group_by(opdiv, aln)|>
  arrange(fiscal_year, .by_group = TRUE)|>
  mutate(next1 = lead(amount),
         next2 = lead(amount, 2))|>
  ungroup()|>
  mutate(event = case_when(
    is.na(prev_amount) ~ NA_character_,
    amount < 0 ~ 'net_deobligation',
    pct_change <= -0.999 & (coalesce(next1, 0) > 0 | coalesce(next2, 0) > 0) ~ 'gap',
    pct_change <= -0.999 ~ 'exit',
    pct_change < 0 ~ 'partial_cut',
    TRUE ~ 'no_cut'))

# Here I keep only the changes that I can measure fairly, which are the ones where
# the prior year had at least the minimum amount of funding.
changes<-panel2|>
  filter(!is.na(prev_amount), prev_amount >= min_base_amt)

# part 7: measure what a normal cut looks like (the baseline)

# Here I count how many baseline program-years fall into each label.
changes|>
  filter(fiscal_year %in% baseline_years)|>
  count(event)

# Here I keep only the baseline partial cuts, which are real reductions that did
# not go to zero. Full exits, gaps, and net de-obligations are a different kind of
# event, so I handle them separately. I flip the sign so that a 25% loss is stored
# as 0.25.
baseline_partial<-changes|>
  filter(fiscal_year %in% baseline_years, event == 'partial_cut')|>
  mutate(cut = -pct_change)

# The 75th percentile is the cut size that 75% of baseline cuts fall below, and
# the 90th percentile is the size that 90% of baseline cuts fall below.
p75_cut<-unname(quantile(baseline_partial$cut, 0.75))
p90_cut<-unname(quantile(baseline_partial$cut, 0.90))

# Here I collect the baseline statistics in one table and save it.
thresholds<-tibble(statistic = c('n', 'median', 'p75', 'p90', 'p95'),
                   value = c(nrow(baseline_partial),
                             quantile(baseline_partial$cut, c(0.50, 0.75, 0.90, 0.95))))

thresholds

write_csv(thresholds, 'data/clean/baseline_thresholds.csv')

# Here I draw a histogram of the baseline cuts. Each bar is a 5 percentage point range
# of cut sizes, and the dashed lines mark the 75th and 90th percentiles.
p_hist<-ggplot(baseline_partial, aes(x = cut)) +
  geom_histogram(binwidth = 0.05, boundary = 0, fill = cb_blue, color = 'white') +
  geom_vline(xintercept = c(p75_cut, p90_cut), linetype = 'dashed', linewidth = 0.8) +
  annotate('text', x = p75_cut, y = Inf, vjust = 1.5, hjust = -0.05, size = 4.5,
           label = paste0('75th percentile: ', round(100 * p75_cut), '%\nCategory 2 begins')) +
  annotate('text', x = p90_cut, y = Inf, vjust = 1.5, hjust = -0.05, size = 4.5,
           label = paste0('90th percentile: ', round(100 * p90_cut), '%\nCategory 3 begins')) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = 'Most Annual Cuts to HHS Grant Programs Are Small',
       subtitle = paste0('Distribution of year-over-year partial cuts, FY', min(baseline_years), ' to FY',
                         max(baseline_years), ' (', nrow(baseline_partial), ' program-years)'),
       x = 'Size of annual cut (percent of prior-year funding)',
       y = 'Number of program-years',
       caption = paste0(source_note, '\nNote: Only programs with at least $1 million in the prior year are included. ',
                        'Cuts to $0 are counted separately as Category 3.')) +
  theme_report()

p_hist

ggsave('output/baseline_cut_histogram.png', plot = p_hist, width = 10, height = 6.5, dpi = 300)

# part 8: sort every program-year into the three tiers

# Here I sort every program-year into a tier. Category 3 covers cuts larger than
# the baseline 90th percentile, plus any program that fell to $0 or went net
# negative. Category 2 covers cuts between the 75th and 90th percentiles, and
# Category 1 is everything else. For the most recent year I mark every Category 2
# and 3 case as provisional, because late award recording can make a recent year
# look worse than it is. Increases count as a cut of zero, and net negative
# amounts give a cut above 100%.
tiers_all<-changes|>
  filter(fiscal_year >= min(baseline_years))|>
  mutate(cut = pmax(-pct_change, 0),
         tier = case_when(
           event %in% c('net_deobligation', 'gap', 'exit') ~ tier3,
           cut > p90_cut ~ tier3,
           cut > p75_cut ~ tier2,
           TRUE ~ tier1),
         provisional = fiscal_year == last_fy & tier != tier1)

# Here I calculate the share of programs in each tier for each year. The
# complete() step adds zeros for tiers that have no programs in a year.
tier_by_year<-tiers_all|>
  count(fiscal_year, tier)|>
  complete(fiscal_year, tier, fill = list(n = 0))|>
  group_by(fiscal_year)|>
  mutate(share = n / sum(n))|>
  ungroup()

tier_by_year

# Here I draw the share of programs in Category 2 and Category 3 over time. The
# grey band marks the COVID surge and its wind-down.
p_tiers<-tier_by_year|>
  filter(tier != tier1)|>
  ggplot(aes(fiscal_year, share, color = tier, linetype = tier, shape = tier)) +
  annotate('rect', xmin = 2019.5, xmax = 2022.5, ymin = -Inf, ymax = Inf,
           alpha = 0.12, fill = 'grey50') +
  annotate('text', x = 2021, y = Inf, vjust = 2, label = 'COVID-19 surge and wind-down') +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = c(cb_orange, cb_blue) |> set_names(c(tier2, tier3))) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = 'The Share of HHS Programs With Large Cuts Has Stayed Within Its Historical Range',
       subtitle = 'Share of programs in Category 2 (Moderate) and Category 3 (Severe), by fiscal year',
       x = 'Fiscal year',
       y = 'Share of programs',
       color = NULL,
       linetype = NULL,
       shape = NULL,
       caption = paste0(source_note, '\nNote: FY2025 is provisional because some awards had not yet been recorded. ',
                        'The shaded band marks the COVID-19 funding surge and wind-down.')) +
  theme_report()

p_tiers

ggsave('output/tier_shares_by_year.png', plot = p_tiers, width = 11, height = 6.5, dpi = 300)

# part 9: check whether FY2025 looks incomplete

# Here I count, for each year, how many programs fell to exactly $0 or went net
# negative. If FY2025 stands out sharply, some of its drops may come from awards
# that were not yet recorded when I downloaded the data.
completeness_check<-changes|>
  filter(fiscal_year >= 2015)|>
  group_by(fiscal_year)|>
  summarise(programs = n(),
            to_zero = sum(amount == 0),
            net_negative = sum(amount < 0),
            share_zero = round(mean(amount == 0), 3),
            share_net_neg = round(mean(amount < 0), 3))

completeness_check

# Here I calculate the dollars lost in Category 3 cases as a share of prior-year
# dollars. Counting programs treats a small program and a huge program equally, so
# this gives me the dollar-weighted view.
dollar_view<-tiers_all|>
  mutate(dollars_lost = pmax(prev_amount - amount, 0))|>
  group_by(fiscal_year)|>
  summarise(total_prior_B = sum(prev_amount) / 1e9,
            lost_cat3_B = sum(dollars_lost[tier == tier3]) / 1e9,
            lost_cat3_pct = lost_cat3_B / total_prior_B)

dollar_view

# part 10: label the likely cause of each recent severe case

# Many large drops are not defunding in the sense that my audience cares about. To
# separate them, I compare each program's funding in the prior year with its
# typical funding before COVID, which I define as the median of its FY2013 to
# FY2019 years with funding.
pre_covid<-panel|>
  filter(fiscal_year <= 2019, amount > 0)|>
  group_by(opdiv, aln)|>
  summarise(pre_median = median(amount), .groups = 'drop')

# Here I list the severe cases in the recent years and assign each one a likely
# cause. The causes are hypotheses based on the dollar patterns and the program
# titles. The FY2025 budget law did not renew earmarks (Congressionally Directed Spending),
# so I label programs funded that way as earmarks that were not renewed.
severe_recent<-tiers_all|>
  filter(fiscal_year %in% recent_years, tier == tier3)|>
  left_join(pre_covid, by = c('opdiv', 'aln'))|>
  mutate(surge_ratio = prev_amount / pre_median,
         lost_millions = (prev_amount - amount) / 1e6,
         cause = case_when(
           aln == '93493' | str_detect(title, regex('congressional', ignore_case = TRUE)) ~ 'Earmark not renewed',
           is.na(pre_median) ~ 'New since 2020 (no pre-COVID history)',
           surge_ratio >= surge_cutoff ~ 'Surge wind-down',
           TRUE ~ 'Established program: check'))

# Here I count how many severe cases, and how many dollars, fall into each cause.
severe_recent|>
  group_by(cause)|>
  summarise(cases = n(),
            lost_billions = sum(lost_millions) / 1e3)|>
  arrange(desc(lost_billions))

# Here I test whether the split between surge and non-surge cases depends on my
# surge cutoff. If the counts barely change, the choice of cutoff is not important.
sensitivity<-map_dfr(c(1.5, 2, 3), function(cut_off) {
  severe_recent|>
    filter(cause %in% c('Surge wind-down', 'Established program: check'))|>
    summarise(cutoff = cut_off,
              surge_cases = sum(surge_ratio >= cut_off, na.rm = TRUE),
              other_cases = sum(surge_ratio < cut_off, na.rm = TRUE))
})

sensitivity

# Here I list the established programs with severe drops. These are the cases that
# I want to investigate and to compare with the terminated grants file.
severe_recent|>
  filter(cause == 'Established program: check')|>
  arrange(desc(lost_millions))|>
  select(opdiv, aln, title, fiscal_year, prev_amount, amount, lost_millions,
         awards, award_actions, provisional)

# part 11: compare the HHS operating divisions

# Here I compare each division's rate of severe cuts in the baseline years with
# its rate in the recent years. A division with only a few programs can swing a
# lot from one case, so I look at the program_years columns before I draw any
# conclusions.
opdiv_compare<-tiers_all|>
  mutate(period = case_when(fiscal_year %in% baseline_years ~ 'baseline',
                            fiscal_year %in% recent_years ~ 'recent'))|>
  filter(!is.na(period))|>
  group_by(opdiv, period)|>
  summarise(program_years = n(),
            severe = sum(tier == tier3),
            rate = severe / program_years,
            .groups = 'drop')|>
  pivot_wider(names_from = period,
              values_from = c(program_years, severe, rate))|>
  mutate(change_pts = 100 * (rate_recent - rate_baseline))|>
  arrange(desc(change_pts))

opdiv_compare

# part 12: watch list of programs that fell to zero or below in FY2025

# Here I list the programs whose FY2025 net funding was zero or negative, with
# their funding history. The FY2025 numbers are provisional, so I check each of
# these against the terminated grants file and the TAGGS grant search before I
# call it defunding.
fy25_watch<-panel2|>
  filter(fiscal_year == last_fy, !is.na(prev_amount), prev_amount >= min_base_amt, amount <= 0)|>
  left_join(pre_covid, by = c('opdiv', 'aln'))|>
  mutate(prev_millions = round(prev_amount / 1e6, 1),
         fy25_millions = round(amount / 1e6, 1),
         pre_covid_millions = round(pre_median / 1e6, 1))|>
  arrange(desc(prev_amount))|>
  select(opdiv, aln, title, prev_millions, fy25_millions,
         pre_covid_millions, awards, award_actions)

fy25_watch

# part 13: a helper to spot-check any single program

# Here I define a function that shows the raw rows for one program for FY2023 to
# FY2025. I look at the number of awards and award actions, because a sharp drop in the
# number of awards in FY2025 suggests that some awards were not yet recorded.
spot_check<-function(aln_code, years = 2023:2025) {
  raw|>
    filter(aln == aln_code, fiscal_year %in% years)|>
    select(fiscal_year, opdiv, aln, assistance_listing,
           number_of_awards, number_of_award_actions, can_award_amount)|>
    arrange(fiscal_year)
}

# These two examples check State Opioid Response and Immunization.
spot_check('93788')

spot_check('93268')

# part 14: save the results

# Here I save each result table as a CSV file, so that the results can be reviewed
# or reused without repeating all of the work above.
write_csv(panel2, 'data/clean/taggs_panel_events.csv')
write_csv(tiers_all, 'data/clean/tiers_all.csv')
write_csv(tier_by_year, 'data/clean/tier_by_year.csv')
write_csv(completeness_check, 'data/clean/completeness_check.csv')
write_csv(dollar_view, 'data/clean/dollar_view.csv')
write_csv(severe_recent, 'data/clean/severe_recent.csv')
write_csv(opdiv_compare, 'data/clean/opdiv_compare.csv')
write_csv(fy25_watch, 'data/clean/fy25_watch.csv')

# PART B: THE ALN LOOKUP

# part 15: find the ALN of each terminated grant (USAspending files)

# The terminated grants file only has award numbers (FAINs) and no program
# numbers (ALNs). The USAspending award files, which I downloaded for FY2023 to
# FY2026, list both for every HHS grant, so here I look up each terminated grant
# in those files. The files are large, so I read only the columns that I need and
# I keep only the rows for the terminated grants.
terminated_file<-'data/terminated/hhs_terminated_grants.csv'
usa_dir<-'data/usaspending'
out_file<-'data/clean/fain_to_aln.csv'

# Here I read the terminated grants file with every column as text.
terminated<-read_csv(terminated_file, col_types = cols(.default = col_character()))

# A FAIN can appear in more than one row, so I keep each one only once.
fains<-terminated|>
  distinct(fain)|>
  pull(fain)

length(fains)

# Here I find the USAspending files. The script stops with an error if there are
# none.
usa_files<-dir_ls(usa_dir, regexp = '(?i)assistance_full.*\\.csv$')

stopifnot(length(usa_files) > 0)

path_file(usa_files)

# Here I define a function that makes award numbers easier to match, by removing
# extra spaces and turning every letter into a capital letter.
fain_key<-function(x) {
  str_to_upper(str_trim(x))
}

wanted<-fain_key(fains)

# Here I define a function that reads one USAspending file. It keeps five columns
# and only the rows whose award number is one of the terminated grants. Each row
# in the file is one transaction (one action on an award), so an award can appear
# many times.
read_usa<-function(path) {
  read_csv(path,
           col_select = c(award_id_fain, cfda_number, cfda_title,
                          awarding_sub_agency_name, action_date),
           col_types = cols(.default = col_character()))|>
    mutate(fain_key = fain_key(award_id_fain))|>
    filter(fain_key %in% wanted)
}

# Here I read all of the files. This is the slow step, and it takes a few minutes.
usa_awards<-map_dfr(usa_files, read_usa)

nrow(usa_awards)

# An award can list more than one program, or change programs over time. For each
# award I count the transactions under each program and keep the program with the
# most transactions. I also record how many programs the award listed.
program_counts<-usa_awards|>
  filter(!is.na(cfda_number))|>
  group_by(fain_key, cfda_number, cfda_title)|>
  summarise(transactions = n(), .groups = 'drop')

n_programs<-program_counts|>
  count(fain_key, name = 'n_programs')

best_program<-program_counts|>
  group_by(fain_key)|>
  arrange(desc(transactions), .by_group = TRUE)|>
  slice(1)|>
  ungroup()|>
  left_join(n_programs, by = 'fain_key')

# Here I build the final table with one row for every FAIN in the terminated
# grants file. USAspending writes the program number with a dot, like 93.268,
# while TAGGS writes it without the dot, like 93268, so I remove the dot.
fain_to_aln<-tibble(fain = fains, fain_key = wanted)|>
  left_join(best_program, by = 'fain_key')|>
  mutate(aln = str_remove(cfda_number, '\\.'),
         aln_title = cfda_title,
         status = case_when(
           is.na(cfda_number) ~ 'not found in the USAspending files',
           n_programs > 1 ~ paste('ok,', n_programs, 'programs listed'),
           TRUE ~ 'ok'))|>
  select(fain, aln, aln_title, status)

write_csv(fain_to_aln, out_file)

# Here I count how many FAINs were matched and how many were not.
fain_to_aln|>
  count(status)

# Here I calculate the share of terminated grants that I matched, for each
# division. A low share for a division means that its results below are less
# reliable.
terminated|>
  distinct(opdiv, fain)|>
  left_join(fain_to_aln, by = 'fain')|>
  group_by(opdiv)|>
  summarise(awards = n(),
            matched = sum(!is.na(aln)),
            share_matched = round(matched / awards, 3))

# Here I look at a few matched awards to check that the program names make sense.
# For example, an award with PREP in its number should be a PREP program.
fain_to_aln|>
  filter(!is.na(aln))|>
  head(10)


# PART C: THE VALIDATION
# part 16: division-level view of the terminated grants
# Here I turn the amounts in the terminated grants file into numbers, and I
# rename the division CMS/CMMI to CMS, so that it matches the TAGGS data.
terminated_num<-terminated|>
  mutate(fiscal_year = as.integer(fiscal_year),
         total_obligated = as.numeric(total_obligated),
         total_expended = as.numeric(total_expended),
         unliquidated_obligations = as.numeric(unliquidated_obligations),
         opdiv_taggs = if_else(opdiv == 'CMS/CMMI', 'CMS', opdiv))

# Here I count the terminated grants and their unliquidated obligations (money
# that was awarded but not yet spent) for each division. I keep only the
# terminations through FY2025, because FY2026 is not in my TAGGS data.
opdiv_terminated<-terminated_num|>
  filter(fiscal_year <= last_fy)|>
  group_by(opdiv = opdiv_taggs)|>
  summarise(terminated_grants = n(),
            terminated_unliquidated_M = sum(unliquidated_obligations) / 1e6,
            .groups = 'drop')

# Here I add up each division's total obligations in FY2024 and FY2025, in
# millions of dollars. The pivot_wider() step creates the columns fy2024 and
# fy2025.
opdiv_totals<-panel2|>
  filter(fiscal_year %in% c(last_fy - 1, last_fy))|>
  group_by(opdiv, fiscal_year)|>
  summarise(total_M = sum(amount) / 1e6, .groups = 'drop')|>
  pivot_wider(names_from = fiscal_year, values_from = total_M, names_prefix = 'fy')

# Here I put the two together. A division with no terminated grants gets zeros.
# The last column compares the terminated dollars with the division's FY2024
# obligations.
opdiv_view<-opdiv_totals|>
  left_join(opdiv_terminated, by = 'opdiv')|>
  mutate(terminated_grants = coalesce(terminated_grants, 0L),
         terminated_unliquidated_M = coalesce(terminated_unliquidated_M, 0),
         change_M = fy2025 - fy2024,
         terminated_pct_of_fy2024 = 100 * terminated_unliquidated_M / fy2024)|>
  arrange(desc(terminated_unliquidated_M))

opdiv_view

write_csv(opdiv_view, 'data/clean/opdiv_terminated_view.csv')


# part 17: test the tiers against the terminated grants (program level)
# Here I keep the FAINs where the lookup worked, with one ALN for each FAIN, and I
# attach the ALN to every terminated grant.
aln_lookup<-fain_to_aln|>
  filter(str_starts(status, 'ok'))|>
  distinct(fain, .keep_all = TRUE)|>
  select(fain, aln, aln_title)

terminated_aln<-terminated_num|>
  left_join(aln_lookup, by = 'fain')

# Here I check how many terminated grants, and how many dollars, I could link to a
# program. If the share is low, the results below are less reliable.
coverage<-terminated_aln|>
  summarise(grants = n(),
            grants_with_aln = sum(!is.na(aln)),
            share_of_grants = grants_with_aln / grants,
            unliquidated_total_M = sum(unliquidated_obligations) / 1e6,
            unliquidated_with_aln_M = sum(unliquidated_obligations[!is.na(aln)]) / 1e6)

coverage

# Here I add up the terminated grants for each program (division plus ALN).
term_by_program<-terminated_aln|>
  filter(!is.na(aln), fiscal_year <= last_fy)|>
  group_by(opdiv = opdiv_taggs, aln)|>
  summarise(terminated_grants = n(),
            terminated_obligated = sum(total_obligated),
            terminated_unliquidated = sum(unliquidated_obligations),
            .groups = 'drop')

# Here I list every program in FY2025 with its funding and its tier. Programs with
# less than $1 million the year before have no tier, because I only measured cuts
# for programs above that size.
fy25_programs<-panel2|>
  filter(fiscal_year == last_fy)|>
  select(opdiv, aln, title, prev_amount, amount)|>
  left_join(tiers_all|>
              filter(fiscal_year == last_fy)|>
              select(opdiv, aln, tier),
            by = c('opdiv', 'aln'))

# Here I link the terminated programs to their FY2025 tier. The intensity is the
# terminated unliquidated dollars divided by the program's FY2024 obligations,
# which tells me how big the terminations were for that program.
validation<-term_by_program|>
  left_join(fy25_programs, by = c('opdiv', 'aln'))|>
  mutate(tier_label = case_when(
    is.na(prev_amount) ~ 'No FY2024 baseline in TAGGS',
    is.na(tier) ~ 'Not tiered (under $1M last year)',
    TRUE ~ tier),
    intensity = if_else(prev_amount > 0, terminated_unliquidated / prev_amount, NA_real_))

# This is my main result. It shows how many terminated programs, grants, and
# dollars fall in each tier.
tier_levels<-c(tier1, tier2, tier3, 'Not tiered (under $1M last year)', 'No FY2024 baseline in TAGGS')

tier_summary<-validation|>
  mutate(tier_label = factor(tier_label, levels = tier_levels))|>
  group_by(tier_label, .drop = FALSE)|>
  summarise(programs = n(),
            terminated_grants = sum(terminated_grants),
            unliquidated_M = sum(terminated_unliquidated) / 1e6,
            .groups = 'drop')|>
  mutate(share_of_programs = programs / sum(programs),
         share_of_dollars = unliquidated_M / sum(unliquidated_M))

tier_summary

# Here I compare the tier mix of the programs with terminated grants against the
# tier mix of all programs in FY2025. If my tiers are a useful signal, the
# terminated programs should be over-represented in Category 3, and the ratio
# should be above 1 for that tier.
base_rate<-tier_by_year|>
  filter(fiscal_year == last_fy)|>
  select(tier_label = tier, all_programs = n, all_share = share)

terminated_tiers<-validation|>
  filter(tier_label %in% c(tier1, tier2, tier3))|>
  count(tier_label, name = 'terminated_programs')|>
  mutate(terminated_share = terminated_programs / sum(terminated_programs))

tier_compare<-base_rate|>
  left_join(terminated_tiers, by = 'tier_label')|>
  mutate(terminated_programs = coalesce(terminated_programs, 0L),
         terminated_share = coalesce(terminated_share, 0),
         ratio = terminated_share / all_share)

tier_compare

# Here I run a formal test of the same question, using only the programs that have
# a tier. It asks whether severe cuts were more common among programs with
# terminated grants than among the other programs. A small p-value (below 0.05)
# would mean that the difference is unlikely to be due to chance.
fy25_flagged<-fy25_programs|>
  filter(!is.na(tier))|>
  left_join(term_by_program|>
              select(opdiv, aln, terminated_unliquidated),
            by = c('opdiv', 'aln'))|>
  mutate(terminated = !is.na(terminated_unliquidated),
         severe = tier == tier3)

flag_table<-table(terminated = factor(fy25_flagged$terminated, levels = c(FALSE, TRUE)),
                  severe = factor(fy25_flagged$severe, levels = c(FALSE, TRUE)))

flag_table

stats::fisher.test(flag_table)

# Here I list the terminated programs whose FY2025 totals looked normal. These are
# the cuts that program totals alone would have missed, which is the main reason
# to look at the terminated grants. The amounts are in millions of dollars.
hidden_cuts<-validation|>
  filter(tier_label == tier1)|>
  arrange(desc(terminated_unliquidated))|>
  transmute(opdiv, aln, title, terminated_grants,
            unliquidated_M = round(terminated_unliquidated / 1e6, 1),
            fy2024_M = round(prev_amount / 1e6, 1),
            fy2025_M = round(amount / 1e6, 1),
            intensity = round(intensity, 3))

hidden_cuts

# Here I list the 25 programs with the most terminated dollars, with their tier.
top_programs<-validation|>
  arrange(desc(terminated_unliquidated))|>
  head(25)|>
  transmute(opdiv, aln, title, tier_label, terminated_grants,
            unliquidated_M = round(terminated_unliquidated / 1e6, 1),
            fy2024_M = round(prev_amount / 1e6, 1),
            fy2025_M = round(amount / 1e6, 1),
            intensity = round(intensity, 3))

top_programs

# Here I count the terminated programs by how big the terminations were compared
# with the program's FY2024 funding, and by tier.
intensity_table<-validation|>
  filter(!is.na(intensity))|>
  mutate(band = cut(intensity,
                    breaks = c(-Inf, 0.01, 0.10, 0.50, Inf),
                    labels = c('under 1%', '1% to 10%', '10% to 50%', 'over 50%')))|>
  count(band, tier_label)

intensity_table

# Here I draw the tier mix of all programs next to the tier mix of the programs
# with terminated grants.
p_valid<-tier_compare|>
  select(tier_label,
         `All programs` = all_share,
         `Programs with terminated grants` = terminated_share)|>
  pivot_longer(-tier_label, names_to = 'group', values_to = 'share')|>
  ggplot(aes(x = tier_label, y = share, fill = group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = scales::percent(share, accuracy = 1)),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 4.5) +
  scale_fill_manual(values = c('All programs' = cb_sky, 'Programs with terminated grants' = cb_vermillion)) +
  scale_x_discrete(labels = scales::label_wrap(14)) +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.12))) +
  labs(title = 'Programs With Terminated Grants Were Not More Likely to Be Flagged as Severe',
       subtitle = 'Tier mix of all programs compared with programs that had terminated grants, FY2025',
       x = NULL,
       y = 'Share of programs',
       fill = NULL,
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list (through December 2025), ',
                        'linked to programs using USAspending award files.\n',
                        'Note: FY2025 tiers are provisional. Only programs with at least $1 million in FY2024 are tiered.')) +
  theme_report()

p_valid

ggsave('output/terminated_vs_tiers.png', plot = p_valid, width = 11, height = 6.5, dpi = 300)

# Here I save the validation results as CSV files.
write_csv(terminated_aln, 'data/clean/terminated_with_aln.csv')
write_csv(validation, 'data/clean/validation_by_program.csv')
write_csv(tier_summary, 'data/clean/validation_tier_summary.csv')
write_csv(tier_compare, 'data/clean/validation_tier_compare.csv')
write_csv(hidden_cuts, 'data/clean/validation_hidden_cuts.csv')
write_csv(top_programs, 'data/clean/validation_top_programs.csv')



# PART D: SUMMARY CHARTS



# part 18: draw the summary charts of the main findings

# In this part I draw four more charts that summarize the main findings. Each chart
# labels its bars with percentages, and each one is saved in the output folder.

# Here I draw the share of programs rated Category 3 (Severe) in each year. I color the
# baseline years, the later years, and FY2025 differently, so that FY2025 can be
# compared with the normal range at a glance.
severe_by_year<-tier_by_year|>
  filter(tier == tier3)|>
  mutate(period = case_when(fiscal_year %in% baseline_years ~ 'Baseline years (FY2014 to FY2019)',
                            fiscal_year == last_fy ~ 'FY2025 (provisional)',
                            TRUE ~ 'Later years'),
         period = factor(period, levels = c('Baseline years (FY2014 to FY2019)', 'Later years', 'FY2025 (provisional)')))

# Here I find the lowest and highest baseline years, so that I can shade the normal
# range behind the bars.
base_low<-min(severe_by_year$share[severe_by_year$fiscal_year %in% baseline_years])
base_high<-max(severe_by_year$share[severe_by_year$fiscal_year %in% baseline_years])

p_severe<-ggplot(severe_by_year, aes(x = fiscal_year, y = share, fill = period)) +
  annotate('rect', xmin = -Inf, xmax = Inf, ymin = base_low, ymax = base_high, fill = 'grey60', alpha = 0.18) +
  annotate('text', x = 2021.5, y = base_high, vjust = -0.6, size = 4.5, color = 'grey25',
           label = paste0('Baseline range: ', scales::percent(base_low, accuracy = 0.1), ' to ',
                          scales::percent(base_high, accuracy = 0.1))) +
  geom_col(width = 0.75) +
  geom_text(aes(label = scales::percent(share, accuracy = 0.1)), vjust = -0.5, size = 4.5) +
  scale_fill_manual(values = c(cb_blue, cb_sky, cb_orange) |> set_names(levels(severe_by_year$period))) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.12))) +
  labs(title = 'Severe Cuts in FY2025 Were Within the Normal Range',
       subtitle = 'Share of programs rated Category 3 (Severe): a cut of more than 65%, or a drop to $0 or below',
       x = 'Fiscal year',
       y = 'Share of programs',
       fill = NULL,
       caption = paste0(source_note, '\nNote: The shaded band shows the range of the baseline years. FY2025 is provisional because some awards had not yet been recorded.')) +
  theme_report()

p_severe

ggsave('output/severe_share_by_year.png', plot = p_severe, width = 11, height = 6.5, dpi = 300)

# Here I compare the tier mix of all programs with the tier mix of the programs that
# had terminated grants, as two bars that each add up to 100%. I put the number of
# programs in each bar's label, and I write each tier's percentage inside the bar. I
# group the labels by tier, so that each percentage lands on its own part of the bar.
tier_mix<-tier_compare|>
  select(tier_label, all_share, terminated_share)|>
  pivot_longer(-tier_label, names_to = 'group', values_to = 'share')|>
  mutate(group = if_else(group == 'all_share',
                         paste0('All programs\n(', sum(tier_compare$all_programs), ')'),
                         paste0('Programs with\nterminated grants\n(', sum(tier_compare$terminated_programs), ')')),
         tier_label = factor(tier_label, levels = c(tier3, tier2, tier1)))

p_mix<-ggplot(tier_mix, aes(x = share, y = group, fill = tier_label)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(share, accuracy = 1), color = tier_label == tier3, group = tier_label),
            position = position_stack(vjust = 0.5), size = 5.5, fontface = 'bold') +
  scale_fill_manual(values = c(cb_blue, cb_orange, cb_light) |> set_names(c(tier3, tier2, tier1))) +
  scale_color_manual(values = c('TRUE' = 'white', 'FALSE' = 'grey10'), guide = 'none') +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.02))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = 'Programs That Lost Grants Were Not More Likely to Be Rated Severe',
       subtitle = 'FY2025 tier mix of all programs compared with programs that had terminated grants',
       x = 'Share of programs',
       y = NULL,
       fill = NULL,
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list (through December 2025). ',
                        'A gap this size could happen by chance alone (Fisher\'s exact test, p = ', round(stats::fisher.test(flag_table)$p.value, 2), ').')) +
  theme_report()

p_mix

ggsave('output/tier_mix_terminated.png', plot = p_mix, width = 11, height = 6, dpi = 300)

# Here I draw the eight programs with the most terminated dollars. The bar color and
# the text after each bar both show the program's FY2025 rating, so that the chart does
# not depend on color alone. The percentage is the program's share of all terminated
# dollars that I could link to a program. I wrap long program names onto two lines
# instead of cutting them off.
top8<-validation|>
  arrange(desc(terminated_unliquidated))|>
  head(8)|>
  mutate(rating = case_when(tier_label == tier1 ~ 'Normal',
                            tier_label == tier2 ~ 'Moderate',
                            tier_label == tier3 ~ 'Severe',
                            TRUE ~ 'Not rated'),
         rating = factor(rating, levels = c('Normal', 'Moderate', 'Severe', 'Not rated')),
         program = str_wrap(paste0(opdiv, ': ', title), 42),
         share = terminated_unliquidated / sum(validation$terminated_unliquidated),
         bar_text = paste0(scales::dollar(terminated_unliquidated / 1e6, accuracy = 1, suffix = 'M'),
                           ' (', scales::percent(share, accuracy = 1), '), ', rating))

p_top<-ggplot(top8, aes(x = terminated_unliquidated / 1e6, y = reorder(program, terminated_unliquidated), fill = rating)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = bar_text), hjust = -0.05, size = 4.5) +
  scale_fill_manual(values = c('Normal' = cb_light, 'Moderate' = cb_orange, 'Severe' = cb_blue, 'Not rated' = 'grey70'),
                    drop = FALSE) +
  scale_x_continuous(labels = scales::label_dollar(suffix = 'M'), expand = expansion(mult = c(0, 0.45))) +
  labs(title = 'Most Terminated Dollars Were in Programs That Looked Normal or Could Not Be Rated',
       subtitle = 'Each label shows the terminated dollars, their share of all terminated dollars, and the program\'s FY2025 rating',
       x = 'Unspent dollars on terminated grants (millions)',
       y = NULL,
       fill = 'FY2025 rating',
       caption = paste0(source_note, '\nNote: "Not rated" means net funding was at or below $0 the year before, ',
                        'so there was no cut to measure. Terminations through FY2025.')) +
  theme_report()

p_top

ggsave('output/top_terminated_programs.png', plot = p_top, width = 12, height = 7.5, dpi = 300)

# Here I split the money on the terminated grants into the part that was already spent
# and the part that was still unspent when the grant was cut. I show each division as
# one bar that adds up to 100%, and I leave out the divisions with fewer than ten
# terminated grants, because their bars would be too small to read.
spent_view<-terminated_num|>
  group_by(opdiv = opdiv_taggs)|>
  summarise(grants = n(),
            spent = sum(total_expended),
            unspent = sum(unliquidated_obligations),
            .groups = 'drop')|>
  filter(grants >= 10)|>
  mutate(division = paste0(opdiv, ' ($', round((spent + unspent) / 1e9, 1), 'B awarded)'))|>
  pivot_longer(c(spent, unspent), names_to = 'part', values_to = 'amount')|>
  group_by(division)|>
  mutate(share = amount / sum(amount),
         total = sum(amount))|>
  ungroup()|>
  mutate(part = factor(if_else(part == 'spent', 'Already spent', 'Unspent, terminated'),
                       levels = c('Unspent, terminated', 'Already spent')))

# Here I calculate the overall totals for the subtitle.
all_spent<-sum(terminated_num$total_expended)
all_unspent<-sum(terminated_num$unliquidated_obligations)

p_spent<-ggplot(spent_view, aes(x = share, y = reorder(division, total), fill = part)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(share, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 5.5, fontface = 'bold') +
  scale_fill_manual(values = c('Already spent' = cb_light, 'Unspent, terminated' = cb_orange)) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.02))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = 'HHS Cut the Unspent Balance of Each Grant',
       subtitle = paste0('The ', scales::comma(nrow(terminated_num)), ' terminated grants were awarded $',
                         round((all_spent + all_unspent) / 1e9, 1), 'B. ',
                         scales::percent(all_unspent / (all_spent + all_unspent), accuracy = 1),
                         ' was still unspent when they were cut.'),
       x = 'Share of money awarded to the terminated grants',
       y = NULL,
       fill = NULL,
       caption = paste0('Source: HHS Grants Terminated list (through December 2025). ',
                        'FDA and CMS are not shown because they had fewer than 10 terminated grants.')) +
  theme_report()

p_spent

ggsave('output/spent_vs_unspent.png', plot = p_spent, width = 11, height = 6, dpi = 300)

# Here I save the table of the eight programs as a CSV file.
write_csv(top8|>
            select(opdiv, aln, title, rating, terminated_grants, terminated_unliquidated, prev_amount, amount, share),
          'data/clean/top_terminated_programs.csv')



# part 19: how, when, and to whom the grants were terminated

# In this part I look at three things in the terminated grants file that a nonprofit
# leader can act on: the reason HHS gave for each termination, the month it happened,
# and the kind of organization that received the grant.

# Here I count the terminations by type. "Departmental Authority" means HHS ended the
# grant because of a change in agency priorities, while "Termination for Cause" means
# HHS ended it because of a problem with the grantee.
term_types<-terminated_num|>
  count(termination_type)|>
  mutate(share = n / sum(n))|>
  arrange(desc(n))

term_types

# Here I count the terminations in each month of 2025. I fill in the months with no
# terminations as zeros, so that every month appears on the chart.
term_months<-terminated_num|>
  mutate(month = floor_date(as.Date(action_date), 'month'))|>
  count(month)|>
  complete(month = seq(as.Date('2025-01-01'), as.Date('2025-12-01'), by = 'month'), fill = list(n = 0))

# Here I calculate the share of terminations that happened from March to June 2025.
spring_share<-sum(term_months$n[month(term_months$month) %in% 3:6 & year(term_months$month) == 2025]) /
  sum(term_months$n)

spring_share

p_months<-ggplot(term_months, aes(x = month, y = n)) +
  geom_col(fill = cb_blue, width = 25) +
  geom_text(aes(label = if_else(n > 0, scales::comma(n), '')), vjust = -0.5, size = 4.5) +
  scale_x_date(date_breaks = '1 month', date_labels = '%b') +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = 'Most Terminations Came in a Few Spring Months',
       subtitle = paste0(scales::percent(spring_share, accuracy = 1),
                         ' of the terminated grants were ended between March and June 2025'),
       x = '2025',
       y = 'Number of grants terminated',
       caption = 'Source: HHS Grants Terminated list (through December 2025). Month of the termination action.') +
  theme_report()

p_months

ggsave('output/terminations_by_month.png', plot = p_months, width = 11, height = 6, dpi = 300)

# Here I sort each recipient into a rough type, using words in its name. This is an
# approximation: a few names may be sorted into the wrong group. I check universities
# first, because some universities also have "department" in their names.
recipient_view<-terminated_num|>
  mutate(recipient_type = case_when(
    str_detect(recipient_name, regex('UNIVERSITY|COLLEGE|REGENTS|INSTITUTE OF TECH|SCHOOL OF MEDICINE', ignore_case = TRUE)) ~ 'Universities',
    str_detect(recipient_name, regex('DEPARTMENT|STATE OF|COUNTY|CITY OF|HEALTH, |COMMONWEALTH|DEPT', ignore_case = TRUE)) ~ 'State and local governments',
    TRUE ~ 'Nonprofits and others'))|>
  group_by(recipient_type)|>
  summarise(grants = n(),
            unspent = sum(unliquidated_obligations),
            .groups = 'drop')|>
  mutate(`Share of grants` = grants / sum(grants),
         `Share of unspent dollars cut` = unspent / sum(unspent))

recipient_view

# Here I draw the share of grants next to the share of dollars for each recipient type.
p_recipients<-recipient_view|>
  select(recipient_type, `Share of grants`, `Share of unspent dollars cut`)|>
  pivot_longer(-recipient_type, names_to = 'measure', values_to = 'share')|>
  ggplot(aes(x = share, y = reorder(recipient_type, share), fill = measure)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = scales::percent(share, accuracy = 1)),
            position = position_dodge(width = 0.75), hjust = -0.15, size = 5) +
  scale_fill_manual(values = c('Share of grants' = cb_sky, 'Share of unspent dollars cut' = cb_orange)) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.12))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = 'Universities Lost the Most Grants, Governments Lost the Most Money',
       subtitle = 'Terminated grants by type of recipient',
       x = NULL,
       y = NULL,
       fill = NULL,
       caption = paste0('Source: HHS Grants Terminated list (through December 2025).\n',
                        'Note: Recipient types are approximate, sorted by words in each recipient\'s name.')) +
  theme_report()

p_recipients

ggsave('output/terminations_by_recipient.png', plot = p_recipients, width = 11, height = 6, dpi = 300)

write_csv(term_types, 'data/clean/termination_types.csv')
write_csv(term_months, 'data/clean/terminations_by_month.csv')
write_csv(recipient_view, 'data/clean/terminations_by_recipient.csv')
