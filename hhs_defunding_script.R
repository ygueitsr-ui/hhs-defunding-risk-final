# hhs_defunding_script
#
# Project: Quantifying Defunding Risk Across HHS Grant Programs
#
# In this script I build a three-tier scale that shows how large each HHS grant
# program's yearly funding cut was, and then I test the scale against the grants
# that HHS terminated in 2025. I also test the funding change as a continuous measure
# with logistic regression, try different cut points, apply the same test to every
# year since FY2015, and check common planning advice against the data. Finally, I
# measure how much of the terminations the reasons given in the executive orders and
# official termination notices can account for. The script has seven parts.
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
# Part E (parts 20 to 24) fits logistic regression models that ask whether a
# program's funding change predicted which programs lost grants in 2025. It tests
# seven cut points, moves the Moderate and Severe lines to five different places,
# and applies the same model to every previous year from FY2015 to FY2024.
#
# Part F (parts 25 to 27) tests three pieces of planning advice: whether funding
# comes back within two years of a large cut, which warning signs lined up with the
# 2025 terminations, and how much of each terminated grant was still unspent.
#
# Part G (parts 28 to 31) shows why grant-level information told more than program
# totals: how small the terminated money was next to each program's total, how HHS
# ended the grants, what the terminated grants were about, and whether a grant in a
# large program was more likely to be terminated than a grant in a small one. In part
# 30, I sort the terminated grants into the reasons that the executive orders and the
# official termination notices gave for ending grants, and I check what those reasons
# leave out.
#
# Policy context. Executive Order 14158 (January 2025) created the Department of
# Government Efficiency (DOGE) and told each agency to set up a DOGE team. Executive
# Order 14222 (February 2025) then directed agencies to review their contracts and
# grants with those teams for termination or modification, and Executive Orders 14151
# and 14173 (January 2025) directed agencies to end programs and grants tied to
# "diversity, equity, and inclusion." DOGE published its own list of terminated grants
# and claimed savings on its "Wall of Receipts" web page. I do not use that list. The
# Government Accountability Office (GAO) found that DOGE's grant savings could not be
# verified for about 96% of the dollars it reported, and that DOGE gave no USAspending
# link for about 98% of the savings it reported for HHS grants (GAO-26-108615, August
# 2026). I use HHS's own list of terminated grants and the USAspending award files
# instead, because they are official records that can be checked award by award.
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
# tools for working with files. The ggtext package lets chart titles, subtitles, and
# notes wrap to the width of the chart on their own, so no line runs off the edge or
# breaks in an awkward place.
library(tidyverse)
library(janitor)
library(fs)
library(ggtext)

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
# also vary the shapes and line types, so the charts do not depend on color alone. Each
# color keeps the same meaning in every chart:
#   blue is the main data, and Category 3 (Severe);
#   vermillion marks the grants and programs that were terminated, and FY2025;
#   orange marks unspent dollars, and Category 2 (Moderate);
#   sky blue marks counts of grants, and light blue is Category 1 (Normal);
#   grey marks "all programs" when it is shown as a point of comparison.
cb_blue<-'#0072B2'
cb_orange<-'#E69F00'
cb_vermillion<-'#D55E00'
cb_sky<-'#56B4E9'
cb_light<-'#CFE3F2'
cb_grey<-'grey65'

# Here I define a helper that writes a share as a whole percent. A share that is above
# zero but rounds to 0% is written as "<1%", so that a small group never looks empty.
pct_label<-function(x) {
  if_else(x > 0 & x < 0.005, '<1%', scales::percent(x, accuracy = 1))
}

# Here I store the source note that I place at the bottom of every chart, so that each
# chart can be understood on its own.
source_note<-'Source: HHS TAGGS, Assistance Listings Summary Report, FY2013 to FY2025. Mandatory programs (Medicaid, Medicare, and CHIP) are excluded.'

# Here I define one chart theme that I reuse for every chart, so that all of my charts
# share the same fonts, bold titles, light grid lines, and left-aligned text.
# The title, subtitle, and notes use text boxes from the ggtext package, which wrap the
# text to the full width of the chart.
theme_report<-function() {
  theme_minimal(base_size = 14) +
    theme(plot.title = element_textbox_simple(face = 'bold', size = 17, lineheight = 1.1,
                                              margin = margin(b = 6)),
          plot.subtitle = element_textbox_simple(color = 'grey30', size = 13, lineheight = 1.2,
                                                 margin = margin(b = 14)),
          plot.caption = element_textbox_simple(color = 'grey40', size = 9.5, lineheight = 1.2,
                                                margin = margin(t = 14)),
          plot.title.position = 'plot',
          plot.caption.position = 'plot',
          plot.margin = margin(15, 25, 10, 15),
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
  scale_color_manual(values = set_names(c(cb_orange, cb_blue), c(tier2, tier3))) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = 'The Share of HHS Programs With Large Cuts Has Stayed Within Its Historical Range',
       subtitle = 'Share of programs in Category 2 (Moderate) and Category 3 (Severe), by fiscal year',
       x = 'Fiscal year',
       y = 'Share of programs',
       color = NULL,
       linetype = NULL,
       shape = NULL,
       caption = paste0(source_note, '\nNote: FY2025 is provisional because agencies can keep recording and adjusting awards after the year closes. ',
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

# USAspending also records whether an award was paid for with COVID-19 emergency
# money. Each emergency law has a letter, called a disaster emergency fund code, and
# the file also gives the amount of COVID-19 money obligated on the award. I keep
# these columns so that I can check, award by award, which terminated grants carried
# pandemic money. Here I list them with the short names that I give them.
covid_cols<-c(defc = 'disaster_emergency_fund_codes_for_overall_award',
              covid_obligated = 'obligated_amount_from_COVID-19_supplementals_for_overall_award')

# Here I define a function that reads one USAspending file. It keeps the columns that
# I need and only the rows whose award number is one of the terminated grants. Each
# row in the file is one transaction (one action on an award), so an award can appear
# many times. If a file does not have the COVID-19 columns, it is still read.
read_usa<-function(path) {
  read_csv(path,
           col_select = c(award_id_fain, cfda_number, cfda_title,
                          awarding_sub_agency_name, action_date, any_of(unname(covid_cols))),
           col_types = cols(.default = col_character()))|>
    rename(any_of(covid_cols))|>
    mutate(fain_key = fain_key(award_id_fain))|>
    filter(fain_key %in% wanted)
}

# Here I read all of the files. This is the slow step, and it takes a few minutes.
usa_awards<-map_dfr(usa_files, read_usa)

# Here I check whether the files had the COVID-19 columns. If one is missing, I add it
# as empty, so that the rest of the script still runs, and the COVID-19 check in
# part 30 will show that it could not be done.
names(covid_cols) %in% names(usa_awards)

usa_awards[setdiff(names(covid_cols), names(usa_awards))]<-NA_character_

# Here I keep one row per award with its fund codes and its COVID-19 money. The amount
# is repeated on every transaction of an award, so I keep the largest one. The codes
# L, M, N, O and P mark the 2020 COVID-19 relief laws, including the CARES Act; U marks
# the December 2020 relief law; and V marks the American Rescue Plan Act of 2021. An
# award counts as COVID-19 funded if it carries one of these codes or any COVID-19
# money.
covid_by_fain<-usa_awards|>
  mutate(covid_obligated = as.numeric(covid_obligated))|>
  group_by(fain_key)|>
  summarise(defc = paste(sort(unique(na.omit(defc))), collapse = ' | '),
            covid_obligated = max(c(0, na.omit(covid_obligated))),
            .groups = 'drop')|>
  mutate(covid_code = str_detect(defc, '(^|[;,|]\\s*)[LMNOPUV](:|;|,|\\s|$)'),
         covid_funded = covid_code | covid_obligated > 0)

# Here I list the fund codes that appear, so that I can see how they are written.
covid_by_fain|>
  count(defc, sort = TRUE)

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

# Here I list the programs with terminated grants that could not be given an FY2025
# rating. A program cannot be rated when it has no FY2024 record in TAGGS, or when its
# FY2024 funding was under $1 million, which includes programs whose FY2024 total was
# zero or below. I keep the reason next to each program so that the reader can see why
# it was left out of the tiers.
unrated_programs<-validation|>
  filter(!tier_label %in% c(tier1, tier2, tier3))|>
  select(opdiv, aln, title, tier_label, prev_amount, terminated_grants, terminated_unliquidated)|>
  arrange(desc(terminated_unliquidated))

unrated_programs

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

# I draw the tier mix of all programs next to the tier mix of the programs with
# terminated grants in part 18.

# Here I save the validation results as CSV files.
write_csv(terminated_aln, 'data/clean/terminated_with_aln.csv')
write_csv(validation, 'data/clean/validation_by_program.csv')
write_csv(tier_summary, 'data/clean/validation_tier_summary.csv')
write_csv(tier_compare, 'data/clean/validation_tier_compare.csv')
write_csv(hidden_cuts, 'data/clean/validation_hidden_cuts.csv')
write_csv(top_programs, 'data/clean/validation_top_programs.csv')
write_csv(unrated_programs, 'data/clean/validation_unrated_programs.csv')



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
  scale_fill_manual(values = set_names(c(cb_blue, cb_sky, cb_vermillion), levels(severe_by_year$period))) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.12))) +
  labs(title = 'Severe Cuts in FY2025 Were Within the Normal Range',
       subtitle = 'Share of programs rated Category 3 (Severe): a cut of more than 65%, or a drop to $0 or below',
       x = 'Fiscal year',
       y = 'Share of programs',
       fill = NULL,
       caption = paste0(source_note, '\nNote: The shaded band shows the range of the baseline years. FY2025 is provisional because agencies can keep recording and adjusting awards after the year closes.')) +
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
  scale_fill_manual(values = set_names(c(cb_blue, cb_orange, cb_light), c(tier3, tier2, tier1))) +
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
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list (through December 2025), linked to programs using USAspending award files. ',
                        'Shares are of the ', scales::dollar(sum(validation$terminated_unliquidated) / 1e6, accuracy = 1, suffix = 'M'),
                        ' unspent on the ', scales::comma(sum(validation$terminated_grants)), ' terminated grants that could be linked to a program.',
                        '\nNote: "Not rated" means net funding was at or below $0 the year before, so there was no cut to measure.')) +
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
# grant under its own authority, while "Termination for Cause" means HHS ended it
# because of a problem with the grantee. Part 29 draws a chart of these types.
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

# Here I mark the date of Executive Order 14222 (February 26, 2025), which directed
# agencies to review their grants with their DOGE teams for termination. I place each
# bar in the middle of its month, so that the line for the order falls between the
# February and March bars instead of running through one of them.
eo_14222_date<-as.Date('2025-02-26')

p_months<-ggplot(term_months, aes(x = month + 14, y = n)) +
  geom_col(fill = cb_blue, width = 25) +
  geom_vline(xintercept = eo_14222_date, linetype = 'dashed', color = 'grey30', linewidth = 0.8) +
  annotate('text', x = eo_14222_date, y = Inf, hjust = 1.03, vjust = 1.5, size = 4.2, color = 'grey25',
           label = 'Executive Order 14222\n(Feb. 26, 2025)') +
  geom_text(aes(label = if_else(n > 0, scales::comma(n), '')), vjust = -0.5, size = 4.5) +
  scale_x_date(breaks = term_months$month + 14, date_labels = '%b') +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = 'Most Terminations Came in a Few Spring Months',
       subtitle = paste0(scales::percent(spring_share, accuracy = 1),
                         ' of the terminated grants were ended between March and June 2025, in the months after Executive Order 14222 ',
                         'directed agencies to review their grants with their DOGE teams for termination.'),
       x = '2025',
       y = 'Number of grants terminated',
       caption = paste0('Source: HHS Grants Terminated list (through December 2025). Month of the termination action. ',
                        'Exec. Order No. 14222, 90 Fed. Reg. 11095 (Mar. 3, 2025).')) +
  theme_report()

p_months

ggsave('output/terminations_by_month.png', plot = p_months, width = 11, height = 6, dpi = 300)

# Here I sort each recipient into a rough type, using words in its name. This is an
# approximation: a few names may be sorted into the wrong group. I check universities
# first, because some universities also have "department" in their names. Many names
# in the file shorten "university" to "UNIV", and the University of Texas medical
# schools start with "UT", so I look for those too.
recipient_type_of<-function(recipient_name) {
  case_when(
    str_detect(recipient_name, regex('UNIVERSITY|\\bUNIV\\b|COLLEGE|REGENTS|INSTITUTE OF TECH|SCHOOL OF MEDICINE|^UT ', ignore_case = TRUE)) ~ 'Universities',
    str_detect(recipient_name, regex('DEPARTMENT|STATE OF|COUNTY|CITY OF|HEALTH, |COMMONWEALTH|DEPT', ignore_case = TRUE)) ~ 'State and local governments',
    TRUE ~ 'Nonprofits and others')
}

recipient_view<-terminated_num|>
  mutate(recipient_type = recipient_type_of(recipient_name))|>
  group_by(recipient_type)|>
  summarise(grants = n(),
            unspent = sum(unliquidated_obligations),
            .groups = 'drop')|>
  mutate(`Share of grants` = grants / sum(grants),
         `Share of unspent dollars cut` = unspent / sum(unspent))

recipient_view

# I draw the chart of recipient types in part 30, after the pandemic-era grants are
# identified, so that it can show the recipients with and without those grants.

write_csv(term_types, 'data/clean/termination_types.csv')
write_csv(term_months, 'data/clean/terminations_by_month.csv')
write_csv(recipient_view, 'data/clean/terminations_by_recipient.csv')


# PART E: DID THE FUNDING TOTALS PREDICT THE TERMINATIONS?

# part 20: build one row per program for the models

# In part 17 I tested the tiers, which sort each program by fixed cut points. A program
# just above a cut point and a program just below it are treated very differently, even
# though their cuts are almost the same. In this part I use the funding change itself,
# as a continuous number, so that the test does not depend on where I draw the lines.

# Here I define a helper that caps a percent change at -100% and +100%. A few programs
# more than doubled in one year, and a few went net negative, which gives a change below
# -100%. Without the cap, those few programs would pull the model toward them. A capped
# value of -100% means that the program lost all of its funding or more.
cap_change<-function(x) {
  pmin(pmax(x, -1), 1)
}

# Here I define a helper that measures how well a model separates two groups. It takes
# every possible pair of one program with the outcome and one program without it, and it
# counts how often the model gave the first program the higher chance. This score is
# called the area under the curve (AUC). A score of 50% means the model does no better
# than a coin flip. Analysts usually treat a score of 70% or more as a useful warning.
auc_score<-function(prob, outcome) {
  pos<-prob[outcome == 1]
  neg<-prob[outcome == 0]
  mean(outer(pos, neg, '>') + 0.5 * outer(pos, neg, '=='))
}

# Here I define a helper that writes a p-value in plain form, so that a very small value
# reads "p < 0.001" instead of "p = 0".
format_p<-function(p) {
  if_else(p < 0.001, 'p < 0.001', paste0('p = ', sprintf('%.2f', p)))
}

# Here I define a helper that turns a fitted logistic regression into a clean table. For
# the funding change I report the odds ratio for a 10 percentage point cut, so that the
# number reads in the direction of the question. An odds ratio above 1 means that a
# bigger cut made the outcome more likely, an odds ratio below 1 means that it made the
# outcome less likely, and an odds ratio of 1 means there is no link. The confidence
# interval is the range of values that fit the data, and the p-value is the chance of
# seeing a link at least this strong if there were no real link at all.
tidy_logit<-function(fit, model_name) {
  est<-coef(summary(fit))
  ci<-confint.default(fit)
  step<-if_else(str_detect(rownames(est), 'change'), -0.1, 1)
  tibble(model = model_name,
         term = rownames(est),
         odds_ratio = exp(est[, 'Estimate'] * step),
         ci_low = pmin(exp(ci[, 1] * step), exp(ci[, 2] * step)),
         ci_high = pmax(exp(ci[, 1] * step), exp(ci[, 2] * step)),
         p_value = est[, 'Pr(>|z|)'],
         programs = nobs(fit))|>
    mutate(term = case_when(
      term == '(Intercept)' ~ 'Intercept',
      term == 'change_2024' ~ 'FY2024 funding cut (per 10 points)',
      term == 'change_2025' ~ 'FY2025 funding cut (per 10 points)',
      term == 'change_prior' ~ 'Prior-year funding cut (per 10 points)',
      term == 'log_size' ~ 'Program size (per 10 times larger)',
      str_detect(term, 'covid_group') ~ paste0('COVID-19 era growth: ', str_remove(term, 'covid_group')),
      str_detect(term, 'factor\\(year\\)') ~ paste0('Year: ', str_remove(term, 'factor\\(year\\)')),
      TRUE ~ term))
}

# Here I put each program's funding for FY2023, FY2024, and FY2025 side by side, with one
# column for each year.
wide_funding<-panel|>
  filter(fiscal_year %in% 2023:2025)|>
  select(opdiv, aln, fiscal_year, amount)|>
  pivot_wider(names_from = fiscal_year, values_from = amount, names_prefix = 'amt_')

# Here I find each program's highest yearly funding in the COVID-19 years, FY2020 to
# FY2022. Later I compare it with the program's typical funding before COVID-19, which I
# calculated in part 10, to see which programs grew the most on emergency money.
covid_peak<-panel|>
  filter(fiscal_year %in% 2020:2022)|>
  group_by(opdiv, aln)|>
  summarise(covid_peak = max(amount), .groups = 'drop')

# Here I build the table for the models, with one row for each program. I keep the
# programs that received at least $1 million in FY2023, so that the FY2024 change can be
# measured fairly, and I use this same set of programs in every test below. The outcome
# is 1 if the program had at least one grant terminated through FY2025, and 0 if not.
# The FY2024 change was public before the 2025 terminations began, so it is a true
# advance warning. The FY2025 change happened in the same year as the terminations, and
# I only measure it for programs with at least $1 million in FY2024, as in the tiers. A
# program "grew 2x or more" if its COVID-19 peak was at least twice its typical funding
# before COVID-19, which is the surge cutoff from part 0.
model_2025<-wide_funding|>
  filter(amt_2023 >= min_base_amt)|>
  left_join(pre_covid, by = c('opdiv', 'aln'))|>
  left_join(covid_peak, by = c('opdiv', 'aln'))|>
  left_join(term_by_program|>
              select(opdiv, aln, terminated_grants, terminated_unliquidated),
            by = c('opdiv', 'aln'))|>
  mutate(terminated = as.integer(!is.na(terminated_grants)),
         change_2024 = cap_change((amt_2024 - amt_2023) / amt_2023),
         change_2025 = if_else(amt_2024 >= min_base_amt, cap_change((amt_2025 - amt_2024) / amt_2024), NA_real_),
         cut_2024 = pmax(-change_2024, 0),
         cut_2025 = pmax(-change_2025, 0),
         negative_2024 = amt_2024 < 0,
         log_size = log10(amt_2023),
         covid_ratio = covid_peak / pre_median,
         covid_group = case_when(
           is.na(pre_median) ~ 'New since 2020',
           covid_ratio >= surge_cutoff ~ 'Grew 2x or more',
           TRUE ~ 'Grew less than 2x'),
         covid_group = factor(covid_group, levels = c('Grew less than 2x', 'Grew 2x or more', 'New since 2020')))

# Here I check how many programs are in the models and how many of them lost grants. A
# few programs with terminated grants drop out because they had less than $1 million in
# FY2023.
model_2025|>
  summarise(programs = n(),
            lost_grants = sum(terminated),
            share_lost = mean(terminated),
            all_programs_with_terminations = nrow(term_by_program))


# part 21: the logistic regression models

# A logistic regression estimates how the chance of a yes-or-no outcome changes as a
# predictor changes. Here the outcome is whether a program lost at least one grant in
# 2025, and the main predictor is the program's funding change as a continuous number. I
# fit four models.
#   Model 1 uses only the FY2024 change, which is the warning that was available ahead
#   of time.
#   Model 2 adds program size, because a large program has more grants that could be cut.
#   Model 3 uses the FY2025 change instead, which is the change in the same year as the
#   terminations.
#   Model 4 adds how much the program grew on COVID-19 era money, to test whether
#   emergency funding was more exposed.
m1<-glm(terminated ~ change_2024, data = model_2025, family = binomial)
m2<-glm(terminated ~ change_2024 + log_size, data = model_2025, family = binomial)
m3<-glm(terminated ~ change_2025 + log_size, data = filter(model_2025, !is.na(change_2025)), family = binomial)
m4<-glm(terminated ~ change_2024 + log_size + covid_group, data = model_2025, family = binomial)

model_list<-list('Model 1: FY2024 change only' = m1,
                 'Model 2: FY2024 change and program size' = m2,
                 'Model 3: FY2025 change and program size' = m3,
                 'Model 4: FY2024 change, size, and COVID-19 growth' = m4)

# Here I collect every coefficient from the four models in one table, as odds ratios.
model_results<-imap_dfr(model_list, tidy_logit)

model_results

# Here I score how well each model separates the programs that lost grants from the
# programs that did not.
model_fit<-imap_dfr(model_list, function(fit, model_name) {
  tibble(model = model_name,
         programs = nobs(fit),
         programs_lost_grants = sum(fit$y),
         auc = auc_score(fitted(fit), fit$y))
})

model_fit

# Here I test whether the $1 million minimum changes the main result. The minimum is a
# judgment call, so I refit Model 1 with three lower minimums and compare the odds ratio,
# its p-value, and the ranking accuracy (AUC). If the results barely change, the finding
# does not depend on where I set the minimum.
min_test<-map_dfr(c(1e6, 5e5, 1e5, 1e4), function(min_amt) {
  test_data<-wide_funding|>
    filter(amt_2023 >= min_amt)|>
    left_join(term_by_program|>
                select(opdiv, aln, terminated_grants),
              by = c('opdiv', 'aln'))|>
    mutate(terminated = as.integer(!is.na(terminated_grants)),
           change_2024 = cap_change((amt_2024 - amt_2023) / amt_2023))|>
    filter(!is.na(change_2024))
  fit<-glm(terminated ~ change_2024, data = test_data, family = binomial)
  est<-coef(summary(fit))['change_2024', ]
  ci<-confint.default(fit)['change_2024', ]
  tibble(minimum = scales::dollar(min_amt),
         programs = nrow(test_data),
         lost_grants = sum(test_data$terminated),
         odds_ratio_10pt_cut = unname(exp(-0.1 * est['Estimate'])),
         ci_low = unname(exp(-0.1 * ci[2])),
         ci_high = unname(exp(-0.1 * ci[1])),
         p_value = unname(est['Pr(>|z|)']),
         ranking_accuracy = auc_score(fitted(fit), test_data$terminated))
})

min_test

write_csv(min_test, 'data/clean/model_minimum_check.csv')

# Here I draw the minimum check as a simple chart. Each row is Model 1 refit with a
# different minimum. The dot is the change in the odds of losing a grant for each 10-point
# funding cut, and the line around it is the 95% confidence interval, which is the range
# of values that fit the data. I keep the row labels short and leave the p-values and
# ranking accuracy out of the chart, because they are in the saved table. I write the
# meaning of each side of the dashed line on the chart itself, so that a reader does not
# need to know what an odds ratio is to read it.
min_view<-min_test|>
  mutate(row_label = paste0(minimum, ' minimum',
                            if_else(minimum == scales::dollar(min_base_amt), ' (used in this report)', ''), '\n',
                            programs, ' programs, ', lost_grants, ' lost grants'),
         row_label = factor(row_label, levels = rev(row_label)))

minimum_title<-if_else(all(min_test$p_value >= 0.05),
                       'Lowering the $1 Million Minimum Did Not Change the Result',
                       'The Result Changed When the $1 Million Minimum Was Lowered')

# I place the two direction labels in the top corners of the chart, far from each other
# and from the dashed line, so that they cannot overlap however narrow the chart is. The
# "no link" label is part of the number 1.00 on the axis.
x_min_lim<-c(0.9, 1.2)
n_min<-nrow(min_view)

p_minimum<-ggplot(min_view, aes(x = odds_ratio_10pt_cut, y = row_label)) +
  geom_vline(xintercept = 1, linetype = 'dashed', color = 'grey40') +
  annotate('text', x = x_min_lim[1], y = n_min + 0.8, label = '\u2190 Lower risk', hjust = 0, size = 4.2, color = 'grey35') +
  annotate('text', x = x_min_lim[2], y = n_min + 0.8, label = 'Higher risk \u2192', hjust = 1, size = 4.2, color = 'grey35') +
  geom_segment(aes(x = ci_low, xend = ci_high, yend = row_label), color = cb_blue, linewidth = 1.4) +
  geom_point(size = 5, color = cb_blue) +
  geom_text(aes(label = sprintf('%.2f', odds_ratio_10pt_cut)), vjust = -1.2, size = 4.5) +
  scale_x_continuous(limits = x_min_lim, breaks = seq(0.9, 1.2, by = 0.05),
                     labels = function(x) if_else(abs(x - 1) < 1e-9, '1.00\n(no link)', sprintf('%.2f', x))) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.1))) +
  labs(title = minimum_title,
       subtitle = paste0('Each dot shows how the odds of losing a grant in 2025 changed with each 10-point funding cut in FY2024. ',
                         'The line around each dot is the range the data allow. ',
                         if_else(all(min_test$ci_low < 1 & min_test$ci_high > 1),
                                 'Every line crosses 1, so no minimum produced a reliable link.',
                                 'A line that does not cross 1 shows a reliable link.')),
       x = 'Change in the odds of losing a grant\nfor each 10-point funding cut',
       y = NULL,
       caption = paste0(source_note, ' Terminated grants: HHS Grants Terminated list, linked to programs using USAspending award files. ',
                        'A program is included if it received at least the minimum in FY2023. Lines show 95% confidence intervals. ',
                        'The p-values and ranking accuracy for each row are saved in data/clean/model_minimum_check.csv.')) +
  theme_report() +
  theme(axis.text.y = element_text(hjust = 0, size = 12, lineheight = 1.1),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank())

p_minimum

ggsave('output/model_minimum_check.png', plot = p_minimum, width = 11, height = 6.5, dpi = 300)

# Here I store the numbers that I use in the chart titles below. I write each title from
# the result, so that the title stays true if the data are updated and the script is run
# again.
auc_m1<-model_fit$auc[1]
p_change_m1<-coef(summary(m1))['change_2024', 'Pr(>|z|)']
coef_change_m1<-coef(m1)[['change_2024']]

# Here I draw the main result of the four models. The dot is the change in the odds of
# losing a grant for each 10-point funding cut, and the line around it is the 95%
# confidence interval, which is the range of values that fit the data. I keep each row
# label short: a plain description of the model and how often it ranks programs
# correctly (the AUC). The p-values and exact intervals are in the saved table, so I
# leave them off the chart. If funding cuts were a warning sign, the dots would sit
# clearly to the right of the dashed line at 1, and the lines would not cross it.
model_short<-c('Model 1: FY2024 change alone',
               'Model 2: FY2024 change and program size',
               'Model 3: FY2025 change and program size',
               'Model 4: FY2024 change, size, and pandemic growth')|>
  set_names(names(model_list))

regression_view<-model_results|>
  filter(str_detect(term, 'funding cut'))|>
  left_join(model_fit|>
              select(model, auc), by = 'model')|>
  mutate(row_label = paste0(model_short[model], '\n',
                            'Ranks programs correctly ', scales::percent(auc, accuracy = 1), ' of the time',
                            if_else(model == names(model_list)[1], '', '\n(mostly because of program size)')),
         row_label = factor(row_label, levels = rev(row_label)))

# Here I also pull out the odds ratio for program size from Model 2. Models 2 to 4 score
# much higher than Model 1, and this number shows that the gain comes from program size
# and not from the funding change. A large program has more grants, so it is more likely
# to have at least one of them terminated.
size_or<-model_results$odds_ratio[model_results$model == names(model_list)[2] &
                                    model_results$term == 'Program size (per 10 times larger)']

# Here I write the title from the results, so that it stays accurate if the data change.
# The title separates three cases. Some models find a reliable link, every estimate leans
# toward more risk without being certain, or the estimates point in different directions.
regression_title<-case_when(
  any(regression_view$p_value < 0.05 & regression_view$odds_ratio > 1) ~
    'In Some Models, Bigger Funding Cuts Made Losing a Grant Clearly More Likely',
  all(regression_view$odds_ratio > 1) ~
    'In Every Model, Bigger Funding Cuts Came With Slightly Higher Odds of Losing a Grant',
  TRUE ~
    'Bigger Funding Cuts Did Not Clearly Change the Odds of Losing a Grant')

# Here I write the subtitle the same way. It first says how to read a dot, and then says
# what the dots and lines show together, in plain words.
all_lines_cross<-all(regression_view$ci_low < 1 & regression_view$ci_high > 1)
regression_subtitle<-paste0(
  'A dot to the right of 1.00 means that bigger funding cuts came with higher odds of losing a grant in 2025. ',
  case_when(
    all_lines_cross & all(regression_view$odds_ratio > 1) ~
      'Every dot leans right, but every line, which shows the range the data allow, also crosses 1.00, so the increase is small and uncertain.',
    all_lines_cross ~
      'Every line, which shows the range the data allow, crosses 1.00, so no model found a clear change in either direction.',
    TRUE ~
      'A line that stays entirely to one side of 1.00 shows a clear link.'))

# As in the minimum check, I place the two direction labels in the top corners of the
# chart, and the "no link" label is part of the number 1.00 on the axis.
x_reg_lim<-c(0.85, 1.2)
n_reg<-nrow(regression_view)

p_regression<-ggplot(regression_view, aes(x = odds_ratio, y = row_label)) +
  geom_vline(xintercept = 1, linetype = 'dashed', color = 'grey40') +
  annotate('text', x = x_reg_lim[1], y = n_reg + 0.8, label = '\u2190 Lower risk', hjust = 0, size = 4.2, color = 'grey35') +
  annotate('text', x = x_reg_lim[2], y = n_reg + 0.8, label = 'Higher risk \u2192', hjust = 1, size = 4.2, color = 'grey35') +
  geom_segment(aes(x = ci_low, xend = ci_high, yend = row_label), color = cb_blue, linewidth = 1.4) +
  geom_point(size = 5, color = cb_blue) +
  geom_text(aes(label = sprintf('%.2f', odds_ratio)), vjust = -1.2, size = 4.5) +
  scale_x_continuous(limits = x_reg_lim, breaks = seq(0.85, 1.2, by = 0.05),
                     labels = function(x) if_else(abs(x - 1) < 1e-9, '1.00\n(no link)', sprintf('%.2f', x))) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.1))) +
  labs(title = regression_title,
       subtitle = regression_subtitle,
       x = 'Change in the odds of losing a grant\nfor each 10-point funding cut',
       y = NULL,
       caption = paste0(source_note, ' Terminated grants: HHS Grants Terminated list, linked to programs using USAspending award files. ',
                        'Programs with at least $1 million in FY2023 (', nrow(model_2025), ' programs, ', sum(model_2025$terminated),
                        ' of which lost grants). Lines show 95% confidence intervals. A coin flip would rank programs correctly 50% of the time. ',
                        'Models 2 to 4 rank better because a program 10 times larger had ', sprintf('%.1f', size_or),
                        ' times the odds of losing at least one grant, since it makes more awards that could be cut. ',
                        'Full results, including p-values, are saved in data/clean/model_odds_ratios.csv.')) +
  theme_report() +
  theme(axis.text.y = element_text(hjust = 0, size = 12, lineheight = 1.1),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank())

p_regression

ggsave('output/model_regression_results.png', plot = p_regression, width = 12, height = 7, dpi = 300)

# Here I draw what Model 1 predicts across the full range of FY2024 funding changes. The
# band around the line is the 95% confidence interval.
curve_data<-tibble(change_2024 = seq(-1, 1, by = 0.02))

curve_pred<-predict(m1, newdata = curve_data, type = 'link', se.fit = TRUE)

curve_data<-curve_data|>
  mutate(prob = plogis(curve_pred$fit),
         low = plogis(curve_pred$fit - 1.96 * curve_pred$se.fit),
         high = plogis(curve_pred$fit + 1.96 * curve_pred$se.fit))

# Here I check the model against what actually happened. I sort the programs into five
# groups by their FY2024 change, and I calculate the share of each group that lost
# grants. Each group is drawn as a short line across its range, with a triangle in the
# middle, so that the groups are spread evenly and their labels do not overlap. I put
# each label above its triangle, unless the triangle sits below the model line, in which
# case I put the label below it so that it does not cross the line.
change_groups<-tibble(group = c('Cut over 50%', 'Cut of 10% to 50%', 'Within 10%', 'Grew 10% to 50%', 'Grew over 50%'),
                      lo = c(-1, -0.5, -0.1, 0.1, 0.5),
                      hi = c(-0.5, -0.1, 0.1, 0.5, 1))

curve_bins<-model_2025|>
  mutate(group = case_when(change_2024 <= -0.5 ~ 'Cut over 50%',
                           change_2024 <= -0.1 ~ 'Cut of 10% to 50%',
                           change_2024 < 0.1 ~ 'Within 10%',
                           change_2024 < 0.5 ~ 'Grew 10% to 50%',
                           TRUE ~ 'Grew over 50%'))|>
  group_by(group)|>
  summarise(programs = n(),
            lost = sum(terminated),
            share_lost = mean(terminated),
            .groups = 'drop')|>
  inner_join(change_groups, by = 'group')|>
  mutate(mid = (lo + hi) / 2,
         model_prob = predict(m1, newdata = tibble(change_2024 = mid), type = 'response'),
         label_above = share_lost >= model_prob | share_lost < 0.06,
         label = paste0(scales::percent(share_lost, accuracy = 1), '\n(', lost, ' of ', programs, ')'))

# Here I write the title from the results. When the link is not statistically clear, the
# title still says which way the line leans, using "somewhat" to signal that it is modest.
curve_title<-case_when(
  p_change_m1 >= 0.05 & coef_change_m1 < 0 ~ 'Programs Whose FY2024 Funding Fell Lost Grants Somewhat More Often Than Programs Whose Funding Grew',
  p_change_m1 >= 0.05 ~ 'Programs Whose FY2024 Funding Grew Lost Grants Somewhat More Often Than Programs Whose Funding Fell',
  coef_change_m1 < 0 ~ 'Programs Whose Funding Fell in FY2024 Were More Likely to Lose Grants in 2025',
  TRUE ~ 'Programs Whose Funding Grew in FY2024 Were More Likely to Lose Grants in 2025')

p_curve<-ggplot(curve_data, aes(x = change_2024, y = prob)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = cb_light) +
  geom_line(color = cb_blue, linewidth = 1.2) +
  geom_segment(data = curve_bins, aes(x = lo + 0.02, xend = hi - 0.02, y = share_lost, yend = share_lost),
               inherit.aes = FALSE, color = cb_vermillion, linewidth = 0.8) +
  geom_point(data = curve_bins, aes(x = mid, y = share_lost), inherit.aes = FALSE,
             color = cb_vermillion, shape = 17, size = 4) +
  geom_text(data = filter(curve_bins, label_above), aes(x = mid, y = share_lost, label = label),
            inherit.aes = FALSE, vjust = -0.5, size = 3.9, lineheight = 0.9) +
  geom_text(data = filter(curve_bins, !label_above), aes(x = mid, y = share_lost, label = label),
            inherit.aes = FALSE, vjust = 1.4, size = 3.9, lineheight = 0.9) +
  scale_x_continuous(labels = scales::percent, breaks = c(-1, -0.5, -0.1, 0.1, 0.5, 1)) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA), expand = expansion(mult = c(0, 0.25))) +
  labs(title = curve_title,
       subtitle = paste0('Blue line: the chance of losing a grant that Model 1 predicts from the FY2024 funding change. ',
                         'The shaded band is the range the data allow. Triangles: the share of programs in each group that actually lost a grant. ',
                         'On its own, the FY2024 change ranks programs correctly ', scales::percent(auc_m1, accuracy = 1),
                         ' of the time, where a coin flip would score 50%.'),
       x = 'Change in program funding from FY2023 to FY2024',
       y = 'Chance of having a grant terminated',
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list, linked to programs using USAspending award files. ',
                        'Changes are capped at -100% and +100%.')) +
  theme_report()

p_curve

ggsave('output/model_funding_change_curve.png', plot = p_curve, width = 12, height = 7, dpi = 300)


# part 22: test different cut points

# Here I test whether a simpler, rougher rule works better than my two tiers. For each
# cut point I flag every program whose cut was larger than that point, and I compare two
# shares. The hit rate is the share of programs that lost grants that the rule flagged.
# The false alarm rate is the share of programs that did not lose grants but were flagged
# anyway. A useful warning sign has a high hit rate and a low false alarm rate. If the
# two rates are about the same, the rule flags programs no better than chance. I run the
# test on both the FY2024 change (one year ahead) and the FY2025 change (the same year).
cut_table<-tibble(cut_point = c(0, 0.10, 0.25, p75_cut, 0.50, p90_cut, 0.999),
                  cut_label = c('Any drop in funding', 'Cut over 10%', 'Cut over 25%',
                                paste0('Cut over ', round(100 * p75_cut), '% (Category 2 line)'),
                                'Cut over 50%',
                                paste0('Cut over ', round(100 * p90_cut), '% (Category 3 line)'),
                                'Drop to $0 or below'))|>
  arrange(cut_point)

# Here I define a function that runs the test for every cut point on one measure. It
# also runs Fisher's exact test, which gives the chance that a gap this size between the
# two groups would appear by luck alone.
cut_point_test<-function(data, cut_var, measure_label) {
  map_dfr(seq_len(nrow(cut_table)), function(i) {
    d<-data|>
      filter(!is.na(.data[[cut_var]]))|>
      mutate(flagged = .data[[cut_var]] > cut_table$cut_point[i])
    flag_tab<-table(factor(d$terminated, levels = c(0, 1)), factor(d$flagged, levels = c(FALSE, TRUE)))
    test<-stats::fisher.test(flag_tab)
    tibble(measure = measure_label,
           cut_label = cut_table$cut_label[i],
           programs = nrow(d),
           flagged = sum(d$flagged),
           hit_rate = mean(d$flagged[d$terminated == 1]),
           false_alarm_rate = mean(d$flagged[d$terminated == 0]),
           share_of_flagged_that_lost_grants = mean(d$terminated[d$flagged]),
           odds_ratio = unname(test$estimate),
           p_value = test$p.value)
  })
}

cut_results<-bind_rows(cut_point_test(model_2025, 'cut_2024', 'FY2024 cut (one year ahead)'),
                       cut_point_test(model_2025, 'cut_2025', 'FY2025 cut (same year)'))

cut_results

# Here I reshape the results so that each cut point has one dot for each group. I order
# the cut points from the loosest rule at the top to the strictest at the bottom. In each
# row I put the label of the smaller share to the left of its dot and the label of the
# larger share to the right of its dot, so that the two labels never overlap. I also
# move the triangle slightly up and the circle slightly down within each row, so that
# both stay visible when the two shares are the same.
dot_offset<-0.14
cut_long<-cut_results|>
  select(measure, cut_label, hit_rate, false_alarm_rate)|>
  pivot_longer(c(hit_rate, false_alarm_rate), names_to = 'group', values_to = 'rate')|>
  mutate(group = if_else(group == 'hit_rate', 'Programs that lost grants', 'Programs that did not lose grants'),
         cut_label = factor(cut_label, levels = rev(cut_table$cut_label)))|>
  group_by(measure, cut_label)|>
  arrange(rate, .by_group = TRUE)|>
  mutate(side = if_else(row_number() == 1, 'left', 'right'))|>
  ungroup()|>
  mutate(y_pos = as.numeric(cut_label) + if_else(group == 'Programs that lost grants', dot_offset, -dot_offset))

cut_wide<-cut_results|>
  mutate(cut_label = factor(cut_label, levels = rev(cut_table$cut_label)),
         y_pos = as.numeric(cut_label))

cut_levels<-levels(cut_long$cut_label)

# Here I write the title from the result. If the only rules that separate the two groups
# also flag a large share of the other programs, the title says so, because such a rule
# is not a useful warning.
sig_rules<-cut_results|>
  filter(p_value < 0.05, hit_rate > false_alarm_rate)

# When a rule does separate the groups but also flags many other programs, I name the
# clearest such rule, the one with the smallest p-value, and say how many of the programs
# that kept their grants it also flagged.
best_rule<-sig_rules|>
  slice_min(p_value, n = 1, with_ties = FALSE)

if (nrow(sig_rules) == 0) {
  cut_title<-'No Cut Point Separated the Programs That Lost Grants From the Rest'
} else if (all(sig_rules$false_alarm_rate >= 0.4)) {
  cut_title<-paste0(if_else(best_rule$cut_label == 'Any drop in funding', 'A Drop in Funding of Any Size', best_rule$cut_label),
                    ' Was the Clearest Warning Sign, but It Also Flagged ',
                    scales::percent(best_rule$false_alarm_rate, accuracy = 1), ' of Programs That Kept Their Grants')
} else {
  cut_title<-'Some Cut Points Flagged the Programs That Lost Grants More Often Than Chance'
}

p_cutpoints<-ggplot(cut_long, aes(x = rate, y = y_pos)) +
  geom_segment(data = cut_wide,
               aes(x = false_alarm_rate, xend = hit_rate, y = y_pos - dot_offset, yend = y_pos + dot_offset),
               color = 'grey75', linewidth = 1.5) +
  geom_point(aes(color = group, shape = group), size = 4) +
  geom_text(data = filter(cut_long, side == 'left'),
            aes(label = scales::percent(rate, accuracy = 1), color = group),
            hjust = 1, nudge_x = -0.025, size = 4, show.legend = FALSE) +
  geom_text(data = filter(cut_long, side == 'right'),
            aes(label = scales::percent(rate, accuracy = 1), color = group),
            hjust = 0, nudge_x = 0.025, size = 4, show.legend = FALSE) +
  facet_wrap(~measure) +
  scale_color_manual(values = c('Programs that lost grants' = cb_vermillion, 'Programs that did not lose grants' = cb_blue)) +
  scale_shape_manual(values = c('Programs that lost grants' = 17, 'Programs that did not lose grants' = 16)) +
  scale_x_continuous(labels = scales::percent, breaks = seq(0, 1, by = 0.25)) +
  scale_y_continuous(breaks = seq_along(cut_levels), labels = cut_levels,
                     expand = expansion(add = 0.5)) +
  expand_limits(x = c(-0.08, 1)) +
  labs(title = cut_title,
       subtitle = paste0('Each row is a rule for flagging a program as at risk. Triangles show the share of programs that lost grants that the rule\n',
                         'flagged, and circles show the share of programs that kept their grants that it also flagged. The farther right a triangle sits\n',
                         'from its circle, the better the rule.'),
       x = 'Share of programs flagged',
       y = NULL,
       color = NULL,
       shape = NULL,
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list, linked to programs using USAspending award files. ',
                        'FY2025 is provisional.\nThe p-value for each cut point (Fisher\'s exact test) is saved in data/clean/model_cut_points.csv.')) +
  theme_report() +
  theme(strip.text = element_text(face = 'bold', size = 13),
        panel.spacing.x = unit(2, 'lines'),
        panel.grid.major.y = element_blank())

p_cutpoints

ggsave('output/model_cut_points.png', plot = p_cutpoints, width = 13, height = 8.5, dpi = 300)


# part 23: move the Moderate and Severe lines together

# In part 22 I moved one line at a time. Here I move both tier lines together and
# rebuild the full three-tier scale each time, so that I can check whether my main
# result depends on where I drew the lines. My tiers use the 75th and 90th percentiles
# of normal cuts in FY2014 to FY2019. Here I also try four other pairs of percentiles,
# from looser lines (more programs rated Moderate or Severe) to stricter lines (fewer
# programs rated Moderate or Severe). For each pair I sort every program into the three
# tiers, and I compare the tier mix of the programs that lost grants with the tier mix
# of the programs that did not. As in part 22, a drop to $0 or below always counts as
# Severe.
tier_pairs<-tibble(moderate_pct = c(0.50, 0.60, 0.70, 0.75, 0.80),
                   severe_pct = c(0.75, 0.80, 0.85, 0.90, 0.95))|>
  mutate(moderate_cut = unname(quantile(baseline_partial$cut, moderate_pct)),
         severe_cut = unname(quantile(baseline_partial$cut, severe_pct)),
         current = moderate_pct == 0.75 & severe_pct == 0.90,
         pair_label = paste0('Moderate over ', round(100 * moderate_cut), '%\nSevere over ', round(100 * severe_cut), '%\n(',
                             round(100 * moderate_pct), 'th and ', round(100 * severe_pct), 'th percentiles)',
                             if_else(current, '\nCurrent tiers', '')))

tier_pairs

# Here I define a helper that sorts cuts into the three tiers for one pair of lines.
assign_tier<-function(cut, moderate_cut, severe_cut) {
  case_when(cut > severe_cut ~ tier3,
            cut > moderate_cut ~ tier2,
            TRUE ~ tier1)
}

# Here I sort every program into the tiers under each pair of lines, using both the
# FY2024 cut (one year ahead) and the FY2025 cut (the same year).
tier_lines_data<-map_dfr(seq_len(nrow(tier_pairs)), function(i) {
  bind_rows(model_2025|>
              transmute(measure = 'FY2024 cut (one year ahead)', terminated, cut = cut_2024),
            model_2025|>
              filter(!is.na(cut_2025))|>
              transmute(measure = 'FY2025 cut (same year)', terminated, cut = cut_2025))|>
    mutate(pair_label = tier_pairs$pair_label[i],
           tier = assign_tier(cut, tier_pairs$moderate_cut[i], tier_pairs$severe_cut[i]))
})

# Here I compare the two groups under each pair of lines. I run two versions of Fisher's
# exact test. The first asks whether programs that lost grants were rated Severe more
# or less often than the other programs. The second asks whether the full tier mix of
# the two groups differs. A p-value below 0.05 would mean that the difference is
# unlikely to be due to chance.
tier_lines_results<-tier_lines_data|>
  group_by(pair_label, measure)|>
  group_modify(function(d, key) {
    lost<-factor(d$terminated, levels = c(0, 1))
    severe_table<-table(lost, factor(d$tier == tier3, levels = c(FALSE, TRUE)))
    mix_table<-table(lost, factor(d$tier, levels = c(tier1, tier2, tier3)))
    tibble(programs = nrow(d),
           lost_grants = sum(d$terminated),
           severe_share_lost = mean(d$tier[d$terminated == 1] == tier3),
           severe_share_other = mean(d$tier[d$terminated == 0] == tier3),
           moderate_or_severe_share_lost = mean(d$tier[d$terminated == 1] != tier1),
           moderate_or_severe_share_other = mean(d$tier[d$terminated == 0] != tier1),
           p_severe = stats::fisher.test(severe_table)$p.value,
           p_tier_mix = stats::fisher.test(mix_table)$p.value)
  })|>
  ungroup()

tier_lines_results

# Here I calculate the tier mix of each group under each pair of lines, for the chart.
tier_lines_mix<-tier_lines_data|>
  mutate(group = if_else(terminated == 1, 'Lost grants', 'Did not lose grants'))|>
  count(pair_label, measure, group, tier)|>
  group_by(pair_label, measure, group)|>
  mutate(share = n / sum(n))|>
  ungroup()|>
  mutate(tier = factor(tier, levels = c(tier3, tier2, tier1)),
         pair_label = factor(pair_label, levels = tier_pairs$pair_label),
         group = factor(group, levels = c('Did not lose grants', 'Lost grants')))

# Here I collect the range of p-values for the Severe comparison, which I describe in
# plain words in the chart note instead of printing them next to every panel.
p_severe_low<-min(tier_lines_results$p_severe)
p_severe_high<-max(tier_lines_results$p_severe)

any_tier_signal<-any(tier_lines_results$p_severe < 0.05 &
                       tier_lines_results$severe_share_lost > tier_lines_results$severe_share_other)

tier_lines_title<-if_else(any_tier_signal,
                          'Some Tier Lines Flagged the Programs That Lost Grants More Often Than Chance',
                          'Moving the Tier Lines Did Not Change the Result')

# Here I draw one panel for each pair of lines (rows) and each measure (columns). Each
# panel shows the tier mix of the programs that did not lose grants and of the programs
# that did. I only label the parts of a bar that are at least 4% wide, so that the
# labels stay readable.
p_tier_lines<-ggplot(tier_lines_mix, aes(x = share, y = group, fill = tier)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = if_else(share >= 0.04, scales::percent(share, accuracy = 1), ''),
                color = tier == tier3, group = tier),
            position = position_stack(vjust = 0.5), size = 3.6, fontface = 'bold') +
  facet_grid(pair_label ~ measure) +
  scale_fill_manual(values = set_names(c(cb_blue, cb_orange, cb_light), c(tier3, tier2, tier1))) +
  scale_color_manual(values = c('TRUE' = 'white', 'FALSE' = 'grey10'), guide = 'none') +
  scale_x_continuous(labels = scales::percent, breaks = c(0, 0.25, 0.5, 0.75, 1),
                     expand = expansion(mult = c(0, 0.02))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = tier_lines_title,
       subtitle = paste0('Tier mix of programs that lost grants and programs that did not, under five ways of drawing the Moderate and Severe lines.\n',
                         'If the tiers were a good warning, the programs that lost grants would have much more dark blue (Severe) under at least one set of lines.'),
       x = 'Share of programs',
       y = NULL,
       fill = NULL,
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list, linked to programs using USAspending award files. FY2025 is provisional.\n',
                        'Note: The lines are percentiles of normal cuts in FY2014 to FY2019. A drop to $0 or below always counts as Severe. ',
                        if_else(any_tier_signal,
                                'In at least one panel, programs that lost grants were rated Severe more often than chance would produce. ',
                                'In every panel, the gap in the share rated Severe could be due to chance alone. '),
                        '(Fisher\'s exact test, p = ', sprintf('%.2f', p_severe_low), ' to ', sprintf('%.2f', p_severe_high),
                        '. All p-values are saved in data/clean/model_tier_lines.csv.)')) +
  theme_report() +
  theme(strip.text.x = element_text(face = 'bold', size = 13),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 10),
        panel.spacing.y = unit(1, 'lines'),
        panel.spacing.x = unit(2.5, 'lines'))

p_tier_lines

ggsave('output/model_tier_lines.png', plot = p_tier_lines, width = 15, height = 13, dpi = 300)

write_csv(tier_lines_results, 'data/clean/model_tier_lines.csv')





# part 24: apply the model to previous years (FY2015 to FY2024)

# Here I test whether a falling program total has ever been a good warning sign, or
# whether 2025 was unusual. The terminated grants list only covers 2025, so I cannot test
# earlier terminations directly. Instead I apply the same logistic regression to every
# earlier year, using the closest outcome that TAGGS records: a Category 3 (Severe) cut.
# For each year from FY2015 to FY2025, the model asks whether a program's funding change
# last year predicted a severe cut this year. If funding changes had been a useful
# warning in normal years, the model would score 70% or more in those years.

# Here I pair each program's change in one year with its tier in the next year.
history_data<-changes|>
  filter(fiscal_year >= min(baseline_years))|>
  transmute(opdiv, aln, year = fiscal_year + 1, change_prior = cap_change(pct_change))|>
  inner_join(tiers_all|>
               transmute(opdiv, aln, year = fiscal_year, severe = as.integer(tier == tier3)),
             by = c('opdiv', 'aln', 'year'))

# Here I fit a separate logistic regression for each year, and I score it in the same way
# as the 2025 models. The odds ratio is for a 10-point cut in the year before.
history_fit<-history_data|>
  group_by(year)|>
  group_modify(function(d, key) {
    m<-glm(severe ~ change_prior, data = d, family = binomial)
    tibble(programs = nrow(d),
           severe_programs = sum(d$severe),
           odds_ratio_10pt_cut = exp(-0.1 * coef(m)[['change_prior']]),
           p_value = coef(summary(m))['change_prior', 'Pr(>|z|)'],
           auc = auc_score(fitted(m), d$severe))
  })|>
  ungroup()

history_fit

# Here I also fit one model that pools all of the earlier years, FY2015 to FY2024, with a
# separate starting point for each year. This gives a single answer for the years before
# the terminations.
h_pooled<-glm(severe ~ change_prior + factor(year), data = filter(history_data, year < last_fy), family = binomial)

pooled_result<-tidy_logit(h_pooled, 'Earlier years pooled (FY2015 to FY2024)')|>
  filter(term == 'Prior-year funding cut (per 10 points)')|>
  mutate(auc = auc_score(fitted(h_pooled), h_pooled$y))

pooled_result

# Here I put the yearly scores and the 2025 termination score (from Model 1) side by side
# for the chart. I count the years in which the model fell short of a useful warning.
sev_label<-'Severe cut, predicted from the prior year\'s funding change'
term_label<-'Grant terminated in 2025, predicted from the FY2024 funding change'

history_plot_data<-bind_rows(
  history_fit|>
    transmute(bar = paste0('FY', year), auc, outcome = sev_label),
  tibble(bar = '2025\nterminations', auc = auc_m1, outcome = term_label))|>
  mutate(bar = factor(bar, levels = bar))

n_weak<-sum(history_fit$auc < 0.7)

# Here I find any year that cleared the 70% bar only because the link ran the other way,
# meaning that programs that grew the year before were the ones more likely to be cut.
reversed_years<-history_fit$year[history_fit$auc >= 0.7 & history_fit$odds_ratio_10pt_cut < 1]

# Here I write the title from the results. It counts the years that cleared the 70% bar,
# and if those years pointed in opposite directions, it says so.
n_strong<-sum(history_fit$auc >= 0.7)
history_title<-case_when(
  n_strong == 0 ~
    paste0('Funding Changes Did Not Reach the Bar for a Useful Warning in Any of ', nrow(history_fit), ' Years Since FY2015'),
  length(reversed_years) > 0 & length(reversed_years) < n_strong ~
    paste0('Funding Changes Gave a Useful Warning in ', n_strong, ' of ', nrow(history_fit),
           ' Years, and Those Years Pointed in Opposite Directions'),
  TRUE ~
    paste0('Funding Changes Gave a Useful Warning in ', n_strong, ' of ', nrow(history_fit), ' Years Since FY2015'))

# Here I draw one bar for each year. I draw the two reference lines first, so that the
# bars sit on top of them, and I write each score inside the top of its bar, so that no
# label crosses a line.
p_history<-ggplot(history_plot_data, aes(x = bar, y = auc, fill = outcome)) +
  geom_hline(yintercept = 0.5, linetype = 'dashed', color = 'grey30') +
  geom_hline(yintercept = 0.7, linetype = 'dotted', color = 'grey30', linewidth = 0.9) +
  geom_col(width = 0.7) +
  geom_text(aes(label = scales::percent(auc, accuracy = 1)), vjust = 1.6, size = 4.2,
            color = 'white', fontface = 'bold') +
  scale_fill_manual(values = set_names(c(cb_blue, cb_vermillion), c(sev_label, term_label))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1), breaks = seq(0, 1, by = 0.1),
                     expand = expansion(mult = c(0, 0.02))) +
  guides(fill = guide_legend(ncol = 1)) +
  labs(title = history_title,
       subtitle = paste0('For each year, the same test asks whether a program\'s funding change in one year predicted a Severe cut the next year. ',
                         'Each bar shows how often the test ranked programs correctly. ',
                         'The dashed line marks a coin flip (50%), and the dotted line marks a useful warning (70%).'),
       x = 'Fiscal year of the outcome',
       y = 'Share of programs ranked correctly',
       fill = NULL,
       caption = paste0(source_note, ' Each bar is a separate logistic regression. ',
                        if_else(length(reversed_years) > 0,
                                paste0('In FY', paste(reversed_years, collapse = ' and FY'),
                                       ', the link ran the other way: programs that grew the year before were more likely to have a Severe cut. '),
                                ''),
                        'Across FY2015 to FY2024 combined, a larger cut was ',
                        if_else(pooled_result$p_value < 0.05, '', 'not '),
                        'reliably linked to a Severe cut the next year (odds ratio ', sprintf('%.2f', pooled_result$odds_ratio), ', ',
                        format_p(pooled_result$p_value), '). FY2025 is provisional.')) +
  theme_report() +
  theme(panel.grid.major.x = element_blank())

p_history

ggsave('output/model_previous_years.png', plot = p_history, width = 13, height = 7, dpi = 300)

# Here I save the model results as CSV files.
write_csv(model_2025, 'data/clean/model_programs_2025.csv')
write_csv(bind_rows(model_results, pooled_result|>
                      select(-auc)), 'data/clean/model_odds_ratios.csv')
write_csv(model_fit, 'data/clean/model_fit.csv')
write_csv(cut_results, 'data/clean/model_cut_points.csv')
write_csv(history_fit, 'data/clean/model_previous_years.csv')



# PART F: TESTING THE PLANNING ADVICE

# part 25: how often funding came back after a large cut

# Some organizations plan to wait out a funding cut, and they expect the money to return
# within a year or two. Here I check how often that happened before COVID-19. I take
# every program with a Category 2 or Category 3 cut in FY2014 to FY2016, and I follow its
# funding for the next three years. I stop at FY2016 so that the follow-up ends by
# FY2019, before COVID-19 money arrived. I count a program as recovered if its funding
# returned to at least 90% of its level before the cut. I save the result as a table.
recovery_years<-2014:2016

recovery<-tiers_all|>
  filter(fiscal_year %in% recovery_years, tier %in% c(tier2, tier3))|>
  select(opdiv, aln, cut_year = fiscal_year, tier, pre_cut = prev_amount)|>
  inner_join(panel|>
               select(opdiv, aln, fiscal_year, amount),
             by = c('opdiv', 'aln'), relationship = 'many-to-many')|>
  mutate(years_after = fiscal_year - cut_year)|>
  filter(years_after %in% 1:3)|>
  mutate(recovered = amount >= 0.9 * pre_cut)

recovery_summary<-recovery|>
  group_by(tier, years_after)|>
  summarise(cuts = n(),
            share_recovered = mean(recovered),
            .groups = 'drop')

recovery_summary


# part 26: which warning signs lined up with the 2025 terminations?

# Here I check common warning signs against what happened in 2025. For each sign I count
# the programs that showed it and the share of them that lost at least one grant. I
# compare each share with the share for all programs, which is the grey bar. A sign is
# useful if its share is well above the grey bar. Some groups are small, so I show the
# number of programs next to each bar.
signal_rate<-function(flag, label, title_phrase) {
  tibble(label = label,
         title_phrase = title_phrase,
         programs = sum(flag, na.rm = TRUE),
         lost_grants = sum(model_2025$terminated[flag %in% TRUE]),
         rate = lost_grants / programs)
}

signals<-bind_rows(
  signal_rate(rep(TRUE, nrow(model_2025)), 'All programs', 'All programs'),
  signal_rate(model_2025$negative_2024, 'FY2024 total was below $0', 'a Negative FY2024 Total'),
  signal_rate(model_2025$cut_2024 > p75_cut,
              paste0('FY2024 cut of more than ', round(100 * p75_cut), '%'),
              paste0('a FY2024 Cut of More Than ', round(100 * p75_cut), '%')),
  signal_rate(model_2025$change_2024 > 0, 'FY2024 funding grew', 'Growing FY2024 Funding'),
  signal_rate(model_2025$covid_group == 'Grew 2x or more',
              'Grew 2x or more on COVID-19 era money',
              'COVID-19 Era Funding Twice Their Earlier Level'),
  signal_rate(model_2025$covid_group == 'New since 2020',
              'New since 2020 (no earlier funding)',
              'No Funding Before 2020'))

signals

# Here I list the programs whose FY2024 total was below $0, because the share for this
# sign rests on very few programs. I add each program's name from the FY2025 program
# list so that the reader can see which programs they are and whether each one lost a
# grant. A total below $0 means the agency took back more money than it awarded that
# year, which mostly happened in programs that were winding down pandemic funding.
negative_programs<-model_2025|>
  filter(negative_2024)|>
  left_join(fy25_programs|>
              select(opdiv, aln, title),
            by = c('opdiv', 'aln'))|>
  select(opdiv, aln, title, amt_2024, terminated)|>
  arrange(amt_2024)

negative_programs

all_rate<-signals$rate[signals$label == 'All programs']

# Here I find the sign with the highest share among the groups with at least ten
# programs, and I use it in the title only if its share is at least one and a half times
# the share for all programs. Groups smaller than ten are too small to rely on.
top_signal<-signals|>
  filter(label != 'All programs', programs >= 10)|>
  slice_max(rate, n = 1, with_ties = FALSE)

# When no large group stands well above the average, I check whether every large group
# sits at or below it, and if so the title says that, because a lower share is itself a
# finding.
large_signals<-signals|>
  filter(label != 'All programs', programs >= 10)

signal_title<-case_when(
  top_signal$rate >= 1.5 * all_rate ~
    paste0('Programs With ', top_signal$title_phrase, ' Were the Most Likely to Lose Grants'),
  all(large_signals$rate <= all_rate) ~
    paste0('Most Funding Patterns Came With an Average or Lower Than Average Chance of Losing a Grant (',
           scales::percent(all_rate, accuracy = 1), ' Overall)'),
  TRUE ~
    'No Funding Pattern Made a Program Much More Likely to Lose Grants')

p_signals<-signals|>
  mutate(is_all = label == 'All programs',
         label = fct_reorder(label, rate))|>
  ggplot(aes(x = rate, y = label, fill = is_all)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = paste0(scales::percent(rate, accuracy = 1), '  (', lost_grants, ' of ', programs, ' programs)')),
            hjust = -0.05, size = 4.5) +
  scale_fill_manual(values = c('TRUE' = cb_grey, 'FALSE' = cb_blue), guide = 'none') +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.5))) +
  labs(title = signal_title,
       subtitle = paste0('Share of programs with each warning sign that had at least one grant terminated in 2025.\n',
                         'The grey bar is the share for all programs. Groups with fewer than 10 programs are too small to rely on.'),
       x = 'Share of programs that lost at least one grant',
       y = NULL,
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list, linked to programs using USAspending award files. ',
                        'Programs with at least $1 million in FY2023 (', nrow(model_2025), ' programs).')) +
  theme_report() +
  theme(panel.grid.major.y = element_blank(),
        plot.margin = margin(10, 25, 10, 10))

p_signals

ggsave('output/warning_signs_2025.png', plot = p_signals, width = 12, height = 6.5, dpi = 300)


# part 27: how much of each terminated grant was still unspent?

# HHS cut the money that had not yet been spent, so a grantee's exposure is its unspent
# balance. Here I check how large that unspent share was for each terminated grant. I
# divide the unspent amount by the total amount awarded, and I leave out the few grants
# with no recorded award amount.
unspent_share<-terminated_num|>
  filter(total_obligated > 0)|>
  mutate(share_unspent = pmin(unliquidated_obligations / total_obligated, 1))

median_unspent<-median(unspent_share$share_unspent)

# Here I also calculate the share of grants that still had more than half of their award
# unspent, and the number of grants that had spent almost nothing (95% or more unspent).
over_half<-mean(unspent_share$share_unspent > 0.5)
almost_none<-sum(unspent_share$share_unspent >= 0.95)

p_unspent<-ggplot(unspent_share, aes(x = share_unspent)) +
  geom_histogram(binwidth = 0.05, boundary = 0, fill = cb_orange, color = 'white') +
  geom_vline(xintercept = median_unspent, linetype = 'dashed', linewidth = 0.8) +
  annotate('text', x = median_unspent, y = Inf, hjust = -0.08, vjust = 1.5, size = 4.5,
           label = paste0('Median: ', scales::percent(median_unspent, accuracy = 1))) +
  scale_x_continuous(labels = scales::percent, breaks = seq(0, 1, by = 0.25)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = paste0('The Typical Terminated Grant Still Had ', scales::percent(median_unspent, accuracy = 1), ' of Its Award Unspent'),
       subtitle = paste0('Each bar counts grants by the share of their award that was not yet spent when HHS ended them.\n',
                         scales::percent(over_half, accuracy = 1), ' of the grants had more than half of their award unspent, and ',
                         almost_none, ' grants had spent almost none of it (95% or more unspent).'),
       x = 'Share of the award still unspent when the grant was terminated',
       y = 'Number of terminated grants',
       caption = paste0('Source: HHS Grants Terminated list (through December 2025). ',
                        nrow(terminated_num) - nrow(unspent_share), ' grants with no recorded award amount are left out.')) +
  theme_report() +
  theme(panel.grid.major.x = element_blank())

p_unspent

ggsave('output/unspent_share_per_grant.png', plot = p_unspent, width = 11, height = 6.5, dpi = 300)

# Here I save the results of this part as CSV files.
write_csv(recovery_summary, 'data/clean/recovery_after_cuts.csv')
write_csv(signals|>
            select(-title_phrase), 'data/clean/warning_signs_2025.csv')
write_csv(negative_programs, 'data/clean/warning_sign_negative_programs.csv')
write_csv(unspent_share|>
            select(opdiv, fain, recipient_name, total_obligated, unliquidated_obligations, share_unspent),
          'data/clean/unspent_share_per_grant.csv')



# PART G: WHY GRANT-LEVEL INFORMATION TOLD MORE THAN PROGRAM TOTALS

# part 28: why program totals missed the terminations

# Parts 20 to 24 show that program totals did not predict which programs lost grants.
# Here I show one reason. For each program with terminated grants, I compare the unspent
# money that was cut with the program's FY2024 total. If the cut was a small slice of
# the total, it could not move the total, so a reader of TAGGS would not see it. Unspent
# balances can build up over several years, so this comparison, if anything, makes the
# slice look bigger than it is. I leave out programs whose FY2024 total was $0 or below,
# or missing, because a share of those totals has no meaning.
dilution<-validation|>
  filter(!is.na(prev_amount), prev_amount > 0)|>
  mutate(slice = terminated_unliquidated / prev_amount,
         slice_band = cut(slice, breaks = c(-Inf, 0.01, 0.05, 0.20, Inf),
                          labels = c('Less than 1%', '1% to 5%', '5% to 20%', 'More than 20%')),
         total_direction = factor(if_else(amount >= prev_amount,
                                          'Program total rose or held steady in FY2025',
                                          'Program total fell in FY2025'),
                                  levels = c('Program total fell in FY2025', 'Program total rose or held steady in FY2025')))

n_small_slice<-sum(dilution$slice < 0.05)
n_rose<-sum(dilution$total_direction == 'Program total rose or held steady in FY2025')
n_left_out<-nrow(validation) - nrow(dilution)

dilution_counts<-dilution|>
  count(slice_band, total_direction, .drop = FALSE)

dilution_totals<-dilution_counts|>
  group_by(slice_band)|>
  summarise(n = sum(n), .groups = 'drop')

dilution

p_dilution<-ggplot(dilution_counts, aes(x = slice_band, y = n, fill = total_direction)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = if_else(n >= 2, as.character(n), ''), group = total_direction),
            position = position_stack(vjust = 0.5), size = 4.5, fontface = 'bold') +
  geom_text(data = dilution_totals, aes(x = slice_band, y = n, label = paste0(n, ' programs')),
            inherit.aes = FALSE, vjust = -0.6, size = 4.5) +
  scale_fill_manual(values = c('Program total rose or held steady in FY2025' = cb_sky,
                               'Program total fell in FY2025' = cb_orange)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = paste0('For ', n_small_slice, ' of ', nrow(dilution), ' Programs, the Terminated Money Was Less Than 5% of the Yearly Total'),
       subtitle = paste0('Unspent money on terminated grants as a share of the program\'s FY2024 total. Cuts this small cannot move a yearly total,\n',
                         'and ', n_rose, ' of these ', nrow(dilution), ' programs saw their total rise or hold steady in FY2025.'),
       x = 'Terminated money as a share of the program\'s FY2024 total',
       y = 'Number of programs',
       fill = NULL,
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list, linked to programs using USAspending award files.\n',
                        'Note: Unspent balances can build up over several years, so this comparison, if anything, overstates the slice. ',
                        n_left_out, ' programs are left out\nbecause their FY2024 total was $0 or below, or missing.')) +
  theme_report() +
  theme(panel.grid.major.x = element_blank())

p_dilution

ggsave('output/terminated_share_of_program_total.png', plot = p_dilution, width = 12, height = 7, dpi = 300)


# part 29: how the grants were terminated

# Here I show the reason HHS gave for each termination. This tells a grantee what kind of
# risk it faces. "Departmental Authority" means HHS ended the grant under its own
# authority, not because of a problem with the grantee. Federal grant rules (2 C.F.R.
# 200.340) allow an agency to end a grant that no longer fits its program goals or
# priorities. "Termination for Cause" means HHS ended the grant because of a problem
# with the grantee, and "Bilateral Termination" means that HHS and the grantee agreed to
# end it. I show the share of grants and the share of unspent dollars for each type.
term_type_view<-terminated_num|>
  group_by(termination_type)|>
  summarise(grants = n(),
            unspent = sum(unliquidated_obligations),
            .groups = 'drop')|>
  mutate(`Share of grants` = grants / sum(grants),
         `Share of unspent dollars` = unspent / sum(unspent),
         type_label = case_when(
           termination_type == 'Departmental Authority' ~ 'HHS\'s own authority\n(not a problem with the grantee)',
           termination_type == 'Termination for Cause' ~ 'For cause\n(a problem with the grantee)',
           termination_type == 'Bilateral Termination' ~ 'By agreement\n(HHS and the grantee agreed)',
           TRUE ~ termination_type))

term_type_view

dept_share<-term_type_view$`Share of grants`[term_type_view$termination_type == 'Departmental Authority']

p_term_types<-term_type_view|>
  select(type_label, `Share of grants`, `Share of unspent dollars`)|>
  pivot_longer(-type_label, names_to = 'measure', values_to = 'share')|>
  ggplot(aes(x = share, y = reorder(type_label, share), fill = measure)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = pct_label(share)),
            position = position_dodge(width = 0.75), hjust = -0.15, size = 5) +
  scale_fill_manual(values = c('Share of grants' = cb_sky, 'Share of unspent dollars' = cb_orange)) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1.1), breaks = seq(0, 1, by = 0.25)) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = paste0(scales::percent(dept_share, accuracy = 1), ' of Terminated Grants Were Ended Under HHS\'s Own Authority, Not for Cause'),
       subtitle = 'Terminated grants by the type of termination HHS recorded',
       x = NULL,
       y = NULL,
       fill = NULL,
       caption = paste0('Source: HHS Grants Terminated list (through December 2025).\n',
                        'Note: Federal grant rules (2 C.F.R. 200.340) allow an agency to end a grant that no longer fits its program goals or priorities.')) +
  theme_report() +
  theme(panel.grid.major.y = element_blank())

p_term_types

ggsave('output/termination_types.png', plot = p_term_types, width = 12, height = 6, dpi = 300)


# part 30: what the terminated grants were about, measured against the stated reasons

# Program totals cannot show what a grant pays for, but the grant's title can. Here I
# sort the terminated grants into the categories that the federal government itself
# named as reasons for ending grants in 2025. I take each category, and the words that
# define it, from the official documents rather than from my own judgment:
#   - Executive Orders 14151 and 14173 (January 2025) directed agencies to end programs
#     and grants tied to "diversity, equity, and inclusion" (DEI).
#   - Executive Order 14168 (January 2025) directed agencies to end the federal funding
#     of "gender ideology" and to make sure grant funds do not promote it.
#   - The National Institutes of Health (NIH) told its staff in March 2025 to terminate
#     grants in four categories, "China", "DEI", "Gender", and "Vaccine Hesitancy",
#     using set wording in each termination notice, and later that month added COVID-19.
#   - On March 24, 2025, the Centers for Disease Control and Prevention (CDC) began
#     sending termination notices for grants funded during the pandemic, stating that
#     "now that the pandemic is over, the grants and cooperative agreements are no longer
#     necessary."
# Executive Order 14222 (February 2025) then directed agencies to review their grants
# with their DOGE teams, which is how these reasons were applied across HHS.
#
# A title can name a subject without the grant having been ended for that reason, and a
# grant can be ended for a reason that its title does not show, so these categories are
# approximate. A grant can fall into more than one category. There is no comparison
# group of grants that were not terminated, so this shows how much of the terminations
# the stated reasons can account for, not how risky each subject was.

# Here I list the categories and the words that identify each one in a grant title. For
# DEI, I keep two rows apart. The first uses only the words named in the executive
# orders, in any form, including "inequity". The second adds related words that the
# orders do not name but that fall under NIH's DEI category, which covered research
# "based primarily on artificial and non-scientific categories, including amorphous equity
# objectives". These are words about minority groups, race and ethnicity, disparities,
# and discrimination, such as "minority", "underrepresented", "disparities", "Black",
# and "Latino", and the names of NIH training programs whose stated purpose is to
# diversify the research workforce (RISE, U-RISE, G-RISE, IMSD, MARC, MOSAIC, ESTEEMED,
# IRACDA, and the National Heart, Lung, and Blood Institute's PRIDE program, whose name
# stands for Programs to Increase Diversity Among Individuals Engaged in Health-Related
# Research). Keeping the two apart lets a reader see how much depends on the wider
# list. I added several of these words after checking the most common words in the
# grants that matched no category (see the check at the end of this part), because they
# belong to the same NIH category but were missing from my first list. For the same
# reason, the gender identity row also includes the terms that health research uses for
# LGBTQ+ people, such as "men who have sex with men" (MSM), "trans women", "sexual
# orientation", and "Two-Spirit". I match "trans" only when a word about people follows
# it, because on its own it also appears in scientific terms such as "trans-ancestry".
policy_categories<-tribble(
  ~category, ~source, ~pattern,
  'COVID-19 and pandemic-era funding, named in the title',
  'CDC and NIH termination notices, March 2025',
  '\\bCOVID|SARS[- ]?COV|CORONAVIRUS|PANDEMIC|\\bARP\\b|AMERICAN RESCUE PLAN|CARES ACT|\\bCRRSA\\b',
  'Diversity, equity, and inclusion: words named in the orders',
  'Executive Orders 14151 and 14173; NIH "DEI" category',
  '\\bDIVERS|EQUIT|\\bINCLUSI|\\bDEIA?\\b',
  'Diversity, equity, and inclusion: related words',
  'NIH "DEI" category',
  paste0('\\bMINORIT|UNDERREPRESENT|UNDERSERVED|DISPARIT|DISCRIMINATION|MICROAGGRESSION|INTERSECTIONAL|\\bRACIS|\\bRACIAL|\\bETHNIC|',
         '\\bBLACK\\b|AFRICAN AMERICAN|\\bLATIN[OAX]|HISPANIC|',
         '[UG]-?RISE|\\bRISE\\b|\\bIMSD\\b|\\bMARC\\b|MOSAIC|ESTEEMED|\\bIRACDA\\b|\\bPRIDE\\b'),
  'Gender identity',
  'Executive Order 14168; NIH "Gender" category',
  paste0('\\bGENDER|TRANSGENDER|\\bLGBT|SEXUAL MINORIT|NON-?BINARY|BISEXUAL|\\bGAY\\b|\\bLESBIAN|\\bQUEER|',
         '\\bMSM\\b|GBMSM|MEN WHO HAVE SEX WITH MEN|SEXUAL ORIENTATION|TWO[- ]SPIRIT|TRANSWOM[AE]N|',
         'TRANS(FEMININE|MASCULINE)|\\bTRANS (WOMEN|WOMAN|MEN|MAN|YOUTH|PEOPLE|INDIVIDUALS)\\b'),
  'Vaccine hesitancy',
  'NIH "Vaccine Hesitancy" category',
  'HESITAN|VACCINE (CONFIDENCE|UPTAKE|ACCEPTANCE)|VACCINATION (UPTAKE|ACCEPTANCE)',
  'China',
  'NIH "China" category',
  '\\bCHINA\\b|\\bCHINESE\\b')

# Many CDC grants that were ended under the March 24, 2025, notices do not say "COVID"
# in their title, because the pandemic money was added to existing programs, such as the
# Epidemiology and Laboratory Capacity program (ELC). Here I add one more category for
# CDC grants with a termination action from March 24 to March 31, 2025, the week the
# CDC sent those notices. This rule uses the date of the notices, not the title.
cdc_notice_start<-as.Date('2025-03-24')
cdc_notice_end<-as.Date('2025-03-31')

# Here I give each terminated grant a number and flag it for each category.
grant_titles<-terminated_num|>
  mutate(grant_id = row_number(),
         unspent = coalesce(unliquidated_obligations, 0),
         title_upper = str_to_upper(coalesce(award_title, '')),
         action_day = as.Date(action_date))|>
  select(grant_id, fain, recipient_name, award_title, title_upper, opdiv, action_day, unspent)

category_flags<-map_dfc(seq_len(nrow(policy_categories)), function(i) {
  tibble(!!policy_categories$category[i] := str_detect(grant_titles$title_upper, policy_categories$pattern[i]))
})|>
  mutate(`COVID-19 and pandemic-era funding, CDC notices of March 24 to 31, 2025` =
           grant_titles$opdiv == 'CDC' & !is.na(grant_titles$action_day) &
           grant_titles$action_day >= cdc_notice_start & grant_titles$action_day <= cdc_notice_end,
         # HHS gave its reason for ending one provider's grants in a press release rather
         # than in an executive order. On March 12, 2025, it said it had stopped placing
         # unaccompanied children with Southwest Key Programs, citing concerns raised by a
         # Justice Department lawsuit that alleged abuse at its shelters, and that it would
         # review the provider's grants. Here I flag that provider's grants by recipient name.
         `Concerns about one shelter provider` =
           grant_titles$opdiv == 'ACF' &
           str_detect(str_to_upper(coalesce(grant_titles$recipient_name, '')), 'SOUTHWEST KEY'))

category_sources<-policy_categories|>
  select(category, source)|>
  add_row(category = 'COVID-19 and pandemic-era funding, CDC notices of March 24 to 31, 2025',
          source = 'CDC termination notices, March 24, 2025')|>
  add_row(category = 'Concerns about one shelter provider',
          source = 'HHS and Department of Justice press release, March 12, 2025')

any_category<-rowSums(category_flags) > 0

# Here I count the grants and unspent dollars in each category, in all of them together
# (counting each grant once), and in none of them.
total_grants<-nrow(grant_titles)
total_unspent<-sum(grant_titles$unspent)

category_view<-map_dfr(names(category_flags), function(cat) {
  flag<-category_flags[[cat]]
  tibble(category = cat,
         grants = sum(flag),
         unspent = sum(grant_titles$unspent[flag]))
})|>
  left_join(category_sources, by = 'category')|>
  bind_rows(tibble(category = 'Any of these reasons',
                   source = NA_character_,
                   grants = sum(any_category),
                   unspent = sum(grant_titles$unspent[any_category])),
            tibble(category = 'None of these reasons',
                   source = NA_character_,
                   grants = sum(!any_category),
                   unspent = sum(grant_titles$unspent[!any_category])))|>
  mutate(share_grants = grants / total_grants,
         share_unspent = unspent / total_unspent)

category_view

share_any_reason<-category_view$share_unspent[category_view$category == 'Any of these reasons']

# Here I build a chart that a reader can take in at a glance. I sort every terminated
# grant into one of four groups, so that each grant is counted once, and I draw two bars
# that each add up to 100%: one for the number of grants and one for the money cut.
# Comparing the two bars shows which reasons involved many small grants and which
# involved a few large ones. A grant that matches more than one reason goes into the
# first group that it matches, in this order: pandemic-era funding, then DEI, then the
# other stated reasons. The detailed results for each reason, including the two kinds of
# DEI words, are saved in the table above and in a CSV file.

# Here I write a helper that draws this kind of chart, so that I can use it again for the
# appendix. It takes one row per grant with a group and its unspent dollars, the groups
# in the order to show them from left to right, and a color for each group.
plot_composition<-function(rows, group_levels, group_colors, title, subtitle, caption) {
  # If the rows have a column called panel, I draw one panel for each of its values,
  # stacked from top to bottom in the order they first appear.
  if (!'panel' %in% names(rows)) {
    rows<-rows|>
      mutate(panel = '')
  }

  # Here I work out where each segment starts and ends myself, so that every percent
  # label sits in the middle of its own colored segment. I leave out the labels
  # of segments under 4%, because they are too narrow to hold the text.
  shares<-rows|>
    group_by(panel, group)|>
    summarise(grants = n(),
              unspent = sum(unspent),
              .groups = 'drop')|>
    group_by(panel)|>
    mutate(`Share of terminated grants` = grants / sum(grants),
           `Share of the money cut` = unspent / sum(unspent))|>
    ungroup()|>
    pivot_longer(c(`Share of terminated grants`, `Share of the money cut`), names_to = 'measure', values_to = 'share')|>
    mutate(panel = factor(panel, levels = unique(rows$panel)),
           group = factor(group, levels = group_levels),
           measure = factor(measure, levels = c('Share of the money cut', 'Share of terminated grants')))|>
    arrange(panel, measure, group)|>
    group_by(panel, measure)|>
    mutate(end = cumsum(share),
           start = end - share,
           middle = start + share / 2)|>
    ungroup()|>
    mutate(bar = as.numeric(measure),
           text_color = if_else(group_colors[as.character(group)] %in% c(cb_blue, cb_vermillion), 'white', 'grey10'),
           label = if_else(share >= 0.035, pct_label(share), ''))

  p<-ggplot(shares) +
    geom_rect(aes(xmin = start, xmax = end, ymin = bar - 0.31, ymax = bar + 0.31, fill = group),
              color = 'white', linewidth = 0.6) +
    geom_text(aes(x = middle, y = bar, label = label, color = text_color), size = 5.4, fontface = 'bold') +
    scale_fill_manual(values = group_colors, breaks = group_levels, name = NULL) +
    scale_color_identity() +
    scale_x_continuous(labels = scales::percent, breaks = seq(0, 1, by = 0.25), expand = expansion(mult = c(0, 0.01))) +
    scale_y_continuous(breaks = 1:2, labels = levels(shares$measure), expand = expansion(add = 0.45)) +
    guides(fill = guide_legend(ncol = 2, byrow = TRUE)) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL, caption = caption) +
    theme_report() +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          panel.grid.minor.x = element_blank(),
          axis.text.y = element_text(size = 15, face = 'bold', color = 'grey15'),
          legend.position = 'top',
          legend.justification = 'left',
          legend.text = element_text(size = 13.5),
          legend.key.size = unit(0.9, 'lines'))

  # Here I add the panels only when there is more than one.
  if (nlevels(shares$panel) > 1) {
    p<-p +
      facet_wrap(~panel, ncol = 1) +
      theme(strip.text = element_text(size = 15, face = 'bold', hjust = 0, color = 'grey10'),
            panel.spacing.y = unit(1.2, 'lines'))
  }

  p
}

reason_levels<-c('Pandemic-era funding',
                 'Diversity, equity, and inclusion (DEI)',
                 'Gender identity, vaccine hesitancy, or China',
                 'Concerns about one shelter provider',
                 'No match in the grant title')
reason_colors<-set_names(c(cb_blue, cb_orange, cb_sky, cb_vermillion, 'grey80'), reason_levels)

reason_rows<-grant_titles|>
  mutate(pandemic = category_flags[['COVID-19 and pandemic-era funding, CDC notices of March 24 to 31, 2025']] |
           category_flags[['COVID-19 and pandemic-era funding, named in the title']],
         dei = category_flags[['Diversity, equity, and inclusion: words named in the orders']] |
           category_flags[['Diversity, equity, and inclusion: related words']],
         other_reason = category_flags[['Gender identity']] | category_flags[['Vaccine hesitancy']] | category_flags[['China']],
         provider = category_flags[['Concerns about one shelter provider']],
         group = case_when(pandemic ~ reason_levels[1],
                           dei ~ reason_levels[2],
                           other_reason ~ reason_levels[3],
                           provider ~ reason_levels[4],
                           TRUE ~ reason_levels[5]))|>
  select(grant_id, group, unspent)

reason_rows|>
  count(group)

# Here I work out the share of grants and of money in each group, so that the chart's
# subtitle can state the main contrast in words.
reason_split<-reason_rows|>
  group_by(group = factor(group, levels = reason_levels))|>
  summarise(grants = n(),
            unspent = sum(unspent),
            .groups = 'drop')|>
  mutate(grant_share = grants / sum(grants),
         money_share = unspent / sum(unspent))

reason_split

p_topics<-plot_composition(
  reason_rows, reason_levels, reason_colors,
  title = paste0('Pandemic-Era Grants Were ', pct_label(reason_split$grant_share[1]), ' of the Grants Cut but ',
                 pct_label(reason_split$money_share[1]), ' of the Money'),
  subtitle = paste0('The top bar splits the ', scales::comma(total_grants), ' grants HHS terminated in 2025 by the reason each one matched, ',
                    'and the bottom bar splits the money cut the same way. DEI grants were ',
                    pct_label(reason_split$grant_share[2]), ' of the grants but ', pct_label(reason_split$money_share[2]),
                    ' of the money, because many were small research and training awards.'),
  caption = paste0('Source: HHS Grants Terminated list (through December 2025). Reasons come from Exec. Orders No. 14151, 14168, and 14173; ',
                   'NIH termination guidance (March 2025); and CDC termination notices (March 24, 2025).\n',
                   'Note: Pandemic-era funding counts CDC grants ended March 24 to 31, 2025, the week of the CDC notices, and grants whose titles name COVID-19. ',
                   'DEI counts titles using the executive orders\' words or related words that NIH applied under its DEI category. ',
                   'A grant that matches more than one reason is counted once, in the first group listed. Shares under 4% are not labeled.'))

p_topics

ggsave('output/terminated_grant_reasons.png', plot = p_topics, width = 13, height = 5.5, dpi = 300)

# Here I check what the categories miss. For the grants that fall into none of the
# categories, I count the most common words in their titles, so that a large subject the
# stated reasons do not cover would show up here. I leave out common English words such
# as "the" and "of", and words that describe the grant rather than its subject, such as
# "grant" and "research". I count each word once per grant and treat plural and singular
# forms as the same word.
filler_words<-c('A', 'AN', 'AND', 'ARE', 'AS', 'AT', 'BE', 'BY', 'FOR', 'FROM', 'IN', 'INTO',
                'IS', 'IT', 'ITS', 'OF', 'ON', 'OR', 'OUR', 'THAT', 'THE', 'THEIR', 'THIS',
                'THROUGH', 'TO', 'VIA', 'WITH', 'WITHIN', 'AMONG', 'ACROSS', 'USING', 'BASED')
grant_words<-c('GRANT', 'AWARD', 'PROGRAM', 'PROJECT', 'COOPERATIVE', 'AGREEMENT', 'SUPPORT',
               'CENTER', 'NATIONAL', 'STATE', 'RESEARCH', 'HEALTH', 'STUDY', 'YEAR', 'PHASE',
               'SUPPLEMENT', 'NEW', 'DEVELOPMENT')

singular<-function(word) {
  case_when(str_length(word) <= 4 ~ word,
            str_detect(word, 'IES$') ~ str_replace(word, 'IES$', 'Y'),
            str_detect(word, '(SS|US|IS)$') ~ word,
            str_detect(word, 'S$') ~ str_remove(word, 'S$'),
            TRUE ~ word)
}

# I also note which agency made most of the grants that use each word.
uncovered_words<-grant_titles|>
  filter(!any_category)|>
  mutate(term = str_split(str_squish(str_replace_all(title_upper, '[^A-Z]+', ' ')), ' '))|>
  select(grant_id, opdiv, unspent, term)|>
  unnest(term)|>
  filter(str_length(term) > 1)|>
  mutate(term = singular(term))|>
  filter(!term %in% c(filler_words, grant_words))|>
  distinct(grant_id, term, .keep_all = TRUE)|>
  group_by(term)|>
  summarise(grants = n(),
            unspent = sum(unspent),
            main_agency = names(which.max(table(opdiv))),
            .groups = 'drop')|>
  mutate(share_of_all_grants = grants / total_grants,
         share_of_all_unspent = unspent / total_unspent)|>
  arrange(desc(grants))

uncovered_words|>
  slice_head(n = 30)
# Here I draw the grants that match none of the stated reasons for the appendix, using
# the same kind of chart. The word count above shows that these grants fall into a few
# clear groups, NIH research on HIV, other NIH research, and a handful of grants at
# other agencies. I sort each grant into one of those groups by its agency and the words
# in its title, and I draw the share of grants and of money in each. The shelter
# provider's grants now have their own stated reason, so they are not in this chart.
n_uncovered<-sum(!any_category)
unspent_uncovered<-sum(grant_titles$unspent[!any_category])

leftover_levels<-c('NIH: HIV research',
                   'NIH: other research',
                   'Other agencies and programs')
leftover_colors<-set_names(c(cb_sky, cb_blue, 'grey80'), leftover_levels)

leftover_rows<-grant_titles|>
  filter(!any_category)|>
  mutate(group = case_when(opdiv == 'NIH' & str_detect(title_upper, '\\bHIV\\b|\\bAIDS\\b') ~ leftover_levels[1],
                           opdiv == 'NIH' ~ leftover_levels[2],
                           TRUE ~ leftover_levels[3]))|>
  select(grant_id, group, unspent)

leftover_rows|>
  count(group)

p_uncovered<-plot_composition(
  leftover_rows, leftover_levels, leftover_colors,
  title = paste0(scales::percent(mean(leftover_rows$group != leftover_levels[3]), accuracy = 1),
                 ' of the Grants That Matched No Stated Reason Were NIH Research Grants'),
  subtitle = paste0('Each bar adds up to 100% of the ', scales::comma(n_uncovered), ' terminated grants that matched none of the reasons the government gave. ',
                    'Together they were ', scales::percent(n_uncovered / total_grants, accuracy = 1), ' of all terminated grants and ',
                    scales::percent(unspent_uncovered / total_unspent, accuracy = 1), ' of the money cut.'),
  caption = paste0('Source: HHS Grants Terminated list (through December 2025).\n',
                   'Note: Groups are based on the agency that made each grant and the words in its title. The HIV group counts NIH grants whose titles say "HIV" or "AIDS". ',
                   'Grants to the shelter provider that HHS named in March 2025 are counted under their own reason and are not shown here. Shares under 4% are not labeled.'))

p_uncovered

ggsave('output/words_in_uncategorized_grants.png', plot = p_uncovered, width = 13, height = 5.5, dpi = 300)

# Here I also count which agencies made the grants that match none of the stated
# reasons, compared with the grants that do, so that the appendix can say where this
# group came from.
reasons_by_agency<-grant_titles|>
  mutate(group = if_else(any_category, 'Matches a stated reason', 'Matches no stated reason'))|>
  group_by(group, opdiv)|>
  summarise(grants = n(),
            unspent = sum(unspent),
            .groups = 'drop')|>
  group_by(group)|>
  mutate(share_grants = grants / sum(grants),
         share_unspent = unspent / sum(unspent))|>
  ungroup()|>
  arrange(group, desc(grants))

reasons_by_agency

# The pandemic-era group above is built from two rules: the grant's title names the
# pandemic, or it is a CDC grant ended in the week of the CDC's March 24, 2025,
# notices. The second rule rests on timing, so here I check it against the funding
# records. For each group I count how many grants USAspending shows as COVID-19
# funded. If the rule is right, nearly all of the notice-week grants should be.
covid_check<-grant_titles|>
  mutate(fain_key = fain_key(fain),
         cdc_notice_week = opdiv == 'CDC' & action_day >= cdc_notice_start & action_day <= cdc_notice_end,
         covid_title = category_flags[['COVID-19 and pandemic-era funding, named in the title']],
         rule = case_when(cdc_notice_week ~ 'CDC grant ended in the notice week',
                          covid_title ~ 'Title names the pandemic (other grants)',
                          TRUE ~ 'All other terminated grants'))|>
  left_join(covid_by_fain, by = 'fain_key')|>
  group_by(rule)|>
  summarise(grants = n(),
            found_in_usaspending = sum(!is.na(covid_funded)),
            unspent_M = sum(unspent) / 1e6,
            unspent_covid_funded_M = sum(unspent[covid_funded %in% TRUE]) / 1e6,
            covid_funded_grants = sum(covid_funded, na.rm = TRUE),
            share_covid_funded = covid_funded_grants / found_in_usaspending,
            .groups = 'drop')

covid_check

# The pandemic money was a one-time pool, and its termination drives most of the
# dollar totals for 2025. To show what the rest of the 2025 terminations looked like,
# here I set the pandemic-era grants aside and repeat the main counts. First I add
# each grant's group and recipient type.
landscape<-grant_titles|>
  left_join(reason_rows|>
              select(grant_id, group), by = 'grant_id')|>
  mutate(pandemic = group == reason_levels[1],
         recipient_type = recipient_type_of(recipient_name))

# Here I write a helper that gives each category's share of the grants and of the
# money, so that I can use it for any grouping.
shares_by<-function(data, var) {
  data|>
    group_by({{ var }})|>
    summarise(grants = n(),
              unspent_M = sum(unspent) / 1e6,
              .groups = 'drop')|>
    mutate(share_grants = grants / sum(grants),
           share_unspent = unspent_M / sum(unspent_M))
}

# Here I compare the totals with and without the pandemic-era grants.
landscape_totals<-bind_rows(landscape|>
                              mutate(scope = 'All terminated grants'),
                            landscape|>
                              filter(!pandemic)|>
                              mutate(scope = 'Without pandemic-era grants'))|>
  group_by(scope)|>
  summarise(grants = n(),
            unspent_M = sum(unspent) / 1e6,
            .groups = 'drop')

landscape_totals

# Here I compare the recipient types with and without the pandemic-era grants.
landscape_recipients<-bind_rows(landscape|>
                                  shares_by(recipient_type)|>
                                  mutate(scope = 'All terminated grants'),
                                landscape|>
                                  filter(!pandemic)|>
                                  shares_by(recipient_type)|>
                                  mutate(scope = 'Without pandemic-era grants'))

landscape_recipients

# Here I look at the stated reasons and the agencies among the grants that are left.
landscape_reasons<-landscape|>
  filter(!pandemic)|>
  shares_by(group)

landscape_reasons

landscape_agencies<-landscape|>
  filter(!pandemic)|>
  shares_by(opdiv)|>
  arrange(desc(grants))

landscape_agencies

# Without the pandemic-era grants, nonprofits held a much larger share of the money.
# Here I check how much of the nonprofits' money came from the ACF program for
# unaccompanied children, which is one large program, and how much came from the rest.
nonprofit_programs<-landscape|>
  filter(!pandemic, recipient_type == 'Nonprofits and others')|>
  mutate(program_group = case_when(opdiv == 'ACF' & str_detect(title_upper, 'UNACCOMPANIED') ~ 'ACF: shelter and care for unaccompanied children',
                                   opdiv == 'NIH' ~ 'NIH research',
                                   TRUE ~ paste0(opdiv, ': other programs')))|>
  shares_by(program_group)|>
  arrange(desc(unspent_M))

nonprofit_programs

# Here I check which recipient types the unaccompanied children grants went to.
shelter_recipients<-landscape|>
  filter(opdiv == 'ACF', str_detect(title_upper, 'UNACCOMPANIED'))|>
  shares_by(recipient_type)

shelter_recipients

# Here I list the nonprofits that lost the most money outside the pandemic-era grants,
# so that I can check by eye that they were sorted into the right recipient type.
top_nonprofits<-landscape|>
  filter(!pandemic, recipient_type == 'Nonprofits and others')|>
  group_by(recipient_name, opdiv)|>
  summarise(grants = n(),
            unspent_M = sum(unspent) / 1e6,
            .groups = 'drop')|>
  arrange(desc(unspent_M))|>
  head(15)

top_nonprofits

# Here I draw the recipient types with and without the pandemic-era grants, using the
# same kind of chart as the stated reasons. The top panel has every terminated grant,
# and the bottom panel has the grants that are left once the pandemic-era grants are
# set aside. The check above shows that the unaccompanied children grants all went to
# one nonprofit shelter provider, so I show that provider as its own group. Otherwise
# one organization would make all nonprofits look more exposed than most of them were.
recipient_levels<-c('Nonprofit shelter provider for unaccompanied children',
                    'Other nonprofits and organizations',
                    'Universities',
                    'State and local governments')
recipient_colors<-set_names(c(cb_orange, cb_vermillion, cb_sky, cb_blue), recipient_levels)

n_pandemic<-sum(landscape$pandemic)
unspent_pandemic<-sum(landscape$unspent[landscape$pandemic])

recipient_groups<-landscape|>
  mutate(group = case_when(recipient_type == 'Nonprofits and others' & opdiv == 'ACF' &
                             str_detect(title_upper, 'UNACCOMPANIED') ~ recipient_levels[1],
                           recipient_type == 'Nonprofits and others' ~ recipient_levels[2],
                           TRUE ~ recipient_type))

recipient_rows<-bind_rows(recipient_groups|>
                            mutate(panel = paste0('All ', scales::comma(total_grants), ' terminated grants')),
                          recipient_groups|>
                            filter(!pandemic)|>
                            mutate(panel = paste0('The ', scales::comma(total_grants - n_pandemic),
                                                  ' grants left after setting aside the pandemic-era grants')))|>
  select(panel, group, unspent)

# Here I work out the numbers that the title and subtitle state.
rest<-recipient_groups|>
  filter(!pandemic)

share_not_government<-1 - sum(rest$unspent[rest$group == 'State and local governments']) / sum(rest$unspent)
shelter_grants<-sum(rest$group == recipient_levels[1])
shelter_unspent<-sum(rest$unspent[rest$group == recipient_levels[1]])

p_recipients<-plot_composition(
  recipient_rows, recipient_levels, recipient_colors,
  title = paste0('Without the Pandemic-Era Grants, Universities and Nonprofits Held ',
                 scales::percent(share_not_government, accuracy = 1), ' of the Money Cut'),
  subtitle = paste0('Each bar adds up to 100%. The ', scales::comma(n_pandemic), ' pandemic-era grants held $',
                    scales::comma(unspent_pandemic / 1e9, accuracy = 0.1), ' billion of the $',
                    scales::comma(total_unspent / 1e9, accuracy = 0.1), ' billion cut, mostly in grants to state and local health departments. ',
                    'Of the money left, ', scales::percent(shelter_unspent / sum(rest$unspent), accuracy = 1), ' was ', shelter_grants,
                    ' grants to a single shelter provider for unaccompanied children.'),
  caption = paste0('Source: HHS Grants Terminated list (through December 2025).\n',
                   'Note: Recipient types are approximate, sorted by words in each recipient\'s name. Pandemic-era grants are CDC grants ended March 24 to 31, 2025, ',
                   'and grants whose titles name COVID-19; USAspending shows that ', covid_check$covid_funded_grants[covid_check$rule == 'CDC grant ended in the notice week'],
                   ' of the ', covid_check$grants[covid_check$rule == 'CDC grant ended in the notice week'], ' CDC notice-week grants carried COVID-19 emergency money.\n',
                   'Many nonprofits also receive HHS money as subrecipients of state and local governments, and those losses do not appear under their names. Shares under 4% are not labeled.'))

p_recipients

ggsave('output/terminations_by_recipient.png', plot = p_recipients, width = 13, height = 8.5, dpi = 300)

# Here I save the results of this part as CSV files.
write_csv(dilution|>
            select(opdiv, aln, title, terminated_grants, terminated_unliquidated, prev_amount, amount, slice, slice_band, total_direction),
          'data/clean/terminated_share_of_program_total.csv')
write_csv(term_type_view|>
            select(-type_label), 'data/clean/termination_types_by_dollars.csv')
write_csv(category_view, 'data/clean/terminated_grant_reasons.csv')
write_csv(reason_split, 'data/clean/terminated_grant_reason_groups.csv')
write_csv(leftover_rows|>
            group_by(group = factor(group, levels = leftover_levels))|>
            summarise(grants = n(),
                      unspent_M = sum(unspent) / 1e6,
                      .groups = 'drop')|>
            mutate(share_grants = grants / sum(grants),
                   share_unspent = unspent_M / sum(unspent_M)),
          'data/clean/unmatched_grant_groups.csv')
write_csv(uncovered_words, 'data/clean/words_in_uncategorized_grants.csv')
write_csv(reasons_by_agency, 'data/clean/stated_reasons_by_agency.csv')
write_csv(covid_check, 'data/clean/covid_funding_check.csv')
write_csv(landscape_totals, 'data/clean/without_pandemic_totals.csv')
write_csv(landscape_recipients, 'data/clean/without_pandemic_recipients.csv')
write_csv(landscape_reasons, 'data/clean/without_pandemic_reasons.csv')
write_csv(landscape_agencies, 'data/clean/without_pandemic_agencies.csv')
write_csv(nonprofit_programs, 'data/clean/without_pandemic_nonprofit_programs.csv')
write_csv(shelter_recipients, 'data/clean/unaccompanied_children_recipients.csv')
write_csv(top_nonprofits, 'data/clean/without_pandemic_top_nonprofits.csv')


# part 31: is program size a useful warning for a single grant?

# In part 21, program size was the strongest predictor of whether a program lost at
# least one grant, and adding it raised ranking accuracy from about 58% to above 80%.
# There are two ways to read that result. One is that grants in large programs were
# riskier. The other is that large programs simply make more awards, so they have more
# chances to lose at least one, even if each of their grants is no riskier than a grant
# anywhere else. Here I test which reading fits the data. I count how many awards each
# program had, and I measure the share of each program's awards that were terminated.
# If that share is about the same for small and large programs, size tells me which
# programs show up on the termination list, but not which grants are at risk.

# Here I read the USAspending files again, this time keeping every award rather than
# only the terminated ones. I keep the award number, the program number, and the date
# of each action, and I keep only actions from FY2023 to FY2025 (October 1, 2022, to
# September 30, 2025), so that I count the awards that were active around the time of
# the terminations. To save memory, I count the actions for each award and program
# within each file before I combine the files. This step is slow, like the first read
# in part 15.
read_usa_all<-function(path) {
  read_csv(path,
           col_select = c(award_id_fain, cfda_number, action_date),
           col_types = cols(.default = col_character()))|>
    filter(!is.na(award_id_fain), !is.na(cfda_number),
           action_date >= '2022-10-01', action_date <= '2025-09-30')|>
    mutate(fain_key = fain_key(award_id_fain))|>
    count(fain_key, cfda_number, name = 'transactions')
}

all_awards<-map_dfr(usa_files, read_usa_all)|>
  group_by(fain_key, cfda_number)|>
  summarise(transactions = sum(transactions), .groups = 'drop')

nrow(all_awards)

# As in part 15, an award can list more than one program, so I assign each award to the
# program with the most transactions. Then I count the awards in each program. I remove
# the dot from the program number so that it matches the TAGGS format.
awards_per_program<-all_awards|>
  group_by(fain_key)|>
  arrange(desc(transactions), .by_group = TRUE)|>
  slice(1)|>
  ungroup()|>
  mutate(aln = str_remove(cfda_number, '\\.'))|>
  count(aln, name = 'active_awards')

# Here I count the distinct terminated awards in each program, using the matches from
# part 15.
terminated_per_program<-fain_to_aln|>
  filter(!is.na(aln))|>
  distinct(fain, aln)|>
  count(aln, name = 'terminated_awards')

# The program table from part 20 has one row for each division and program number, and
# a few program numbers are shared by more than one division. The USAspending award
# counts only have the program number, so joining them to each row would count the same
# awards twice. Here I combine the rows that share a program number, adding up their
# funding, so that each program number appears once.
size_base<-model_2025|>
  group_by(aln)|>
  summarise(amt_2023 = sum(amt_2023),
            amt_2024 = sum(amt_2024),
            terminated = max(terminated),
            .groups = 'drop')|>
  mutate(change_2024 = cap_change((amt_2024 - amt_2023) / amt_2023),
         log_size = log10(amt_2023))

# Here I check how many rows I combined.
tibble(rows_before = nrow(model_2025), programs_after = nrow(size_base))

# Here I add the award counts to the combined program table, and I sort the programs
# into four size groups by their FY2023 funding. A terminated award must have been
# active, so if a program shows fewer active awards than terminated ones, I use the
# terminated count instead.
size_view<-size_base|>
  left_join(awards_per_program, by = 'aln')|>
  left_join(terminated_per_program, by = 'aln')|>
  mutate(terminated_awards = replace_na(terminated_awards, 0),
         active_awards = pmax(replace_na(active_awards, 0), terminated_awards),
         size_group = cut(amt_2023, breaks = c(1e6, 1e7, 1e8, 1e9, Inf), right = FALSE,
                          labels = c('$1 million to\n$10 million', '$10 million to\n$100 million',
                                     '$100 million to\n$1 billion', '$1 billion\nor more')))

# Here I check how many programs I could not find in the USAspending files. These
# programs still count in the program-level shares, but they add no awards to the
# award-level shares.
size_view|>
  summarise(programs = n(),
            programs_without_awards = sum(active_awards == 0),
            active_awards = sum(active_awards),
            terminated_awards = sum(terminated_awards))

# Here I summarize each size group. The first share is the one the models in part 21
# predict: the share of programs that lost at least one grant. The second share is the
# one that matters to a single grantee: the share of the group's awards that were
# terminated.
size_summary<-size_view|>
  group_by(size_group)|>
  summarise(programs = n(),
            programs_lost = sum(terminated),
            share_programs_lost = programs_lost / programs,
            median_awards_per_program = median(active_awards),
            active_awards = sum(active_awards),
            terminated_awards = sum(terminated_awards),
            share_awards_terminated = terminated_awards / active_awards,
            .groups = 'drop')

size_summary

write_csv(size_summary, 'data/clean/size_check_by_group.csv')

# Here I fit a model of the share of each program's awards that were terminated. Each
# active award counts as one try, and each terminated award counts as a yes. If size
# mattered only because large programs make more awards, the odds ratio for size should
# be close to 1 here, even though it was about 3.9 in part 21.
award_model<-glm(cbind(terminated_awards, active_awards - terminated_awards) ~ change_2024 + log_size,
                 data = filter(size_view, active_awards > 0), family = binomial)

award_results<-tidy_logit(award_model, 'Award-level model')

award_results

write_csv(award_results, 'data/clean/size_check_award_model.csv')

# Here I write the chart title from the result. I compare the share of awards
# terminated in the largest size group with the share in the smallest group.
award_rates<-size_summary$share_awards_terminated
size_ratio<-award_rates[length(award_rates)] / award_rates[1]

size_term<-award_results|>
  filter(term == 'Program size (per 10 times larger)')

# Here I write the chart title from both the group shares and the model. If the share of
# grants terminated was much higher in the largest programs, the title says so. If the
# model finds a reliable but small rise, the title says the grants were only slightly
# riskier. Otherwise it says they were not riskier.
size_title<-case_when(
  size_ratio >= 1.5 ~ 'Grants in Larger Programs Were More Likely to Be Terminated',
  size_term$odds_ratio > 1 & size_term$p_value < 0.05 ~ 'Larger Programs Lost Grants Far More Often, but Their Individual Grants Were Only Slightly Riskier',
  size_term$odds_ratio < 1 & size_term$p_value < 0.05 ~ 'Larger Programs Lost Grants More Often, but Each of Their Grants Was Less Likely to Be Cut',
  TRUE ~ 'Larger Programs Lost Grants More Often, but Their Individual Grants Were Not Riskier')

# Here I put the two shares side by side, one panel for programs and one for awards.
size_long<-bind_rows(
  size_summary|>
    transmute(size_group,
              measure = 'Share of programs that lost\nat least one grant',
              share = share_programs_lost,
              label = paste0(pct_label(share_programs_lost), '\n(', programs_lost, ' of ', programs, ')')),
  size_summary|>
    transmute(size_group,
              measure = "Share of the group's grants\nthat were terminated",
              share = share_awards_terminated,
              label = paste0(scales::percent(share_awards_terminated, accuracy = 0.01), '\n(',
                             scales::comma(terminated_awards), ' of ', scales::comma(active_awards), ')')))|>
  mutate(measure = factor(measure, levels = unique(measure)))

p_size<-ggplot(size_long, aes(x = size_group, y = share, fill = measure)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = label), vjust = -0.25, size = 4, lineheight = 0.9) +
  facet_wrap(~measure, scales = 'free_y') +
  scale_fill_manual(values = c(cb_blue, cb_orange)) +
  scale_y_continuous(labels = function(x) if (max(x, na.rm = TRUE) < 0.05) scales::percent(x, accuracy = 0.01) else scales::percent(x, accuracy = 1),
                     expand = expansion(mult = c(0, 0.3))) +
  labs(title = size_title,
       subtitle = paste0('Programs are grouped by how much funding they received in FY2023. The left panel shows the share of ',
                         'programs in each group that lost at least one grant. The right panel shows the share of all grants ',
                         'in each group that were terminated, which is closer to the risk that any single grantee faced.'),
       x = 'Program funding in FY2023',
       y = NULL,
       caption = paste0(source_note, '\nTerminated grants: HHS Grants Terminated list, linked to programs using USAspending award files. ',
                        'Active grants are awards with at least one recorded action from FY2023 to FY2025. ',
                        'A statistical model of each program\'s share of grants terminated found that a grant in a program ten times larger had ',
                        scales::percent(abs(size_term$odds_ratio - 1), accuracy = 1),
                        if_else(size_term$odds_ratio >= 1, ' higher', ' lower'),
                        ' odds of being terminated (odds ratio ', sprintf('%.2f', size_term$odds_ratio), ', ', format_p(size_term$p_value), ').')) +
  theme_report() +
  theme(strip.text = element_text(face = 'bold', size = 13),
        panel.spacing.x = unit(2.5, 'lines'),
        panel.grid.major.x = element_blank())

p_size

ggsave('output/size_check.png', plot = p_size, width = 13, height = 7.5, dpi = 300)
