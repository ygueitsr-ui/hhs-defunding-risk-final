# What Budget Totals Can and Cannot Tell Nonprofits About HHS Grant Terminations

This repository holds the R code behind my report, *What Budget Totals Can and Cannot Tell Nonprofits About HHS Grant Terminations: Why the Grant Itself Matters Most*. The report is written for leaders of member organizations of the National Council of Nonprofits.

The project asks whether the yearly funding totals of U.S. Department of Health and Human Services (HHS) grant programs can warn nonprofits which grants are likely to be cut. To answer it, I build a three-tier scale of yearly funding cuts, Category 1 (Normal), Category 2 (Moderate) and Category 3 (Severe), and test it against the 1,816 grants that HHS terminated in 2025. I then look at the terminated grants themselves to see what they paid for, who held them and how much money was still unspent.

## Main findings

- Budget totals gave little warning. The share of programs with a Severe cut in FY2025 stayed within its normal range, even as terminations surged in the spring of 2025.
- Budget data show where terminations may appear. Programs whose funding fell in FY2024 lost grants more often than other programs (24% compared with 13%), larger cuts came with slightly higher odds of losing a grant, and the largest programs were by far the most likely to lose at least one grant.
- A grant's own records show where the risk was. Grants that matched the reasons the government gave for ending grants held about 95% of the unspent money. Most of the money came from one pandemic-era cancellation, and the rest reached work tied to diversity, equity and inclusion (DEI), research on LGBTQIA+ health and HIV, and one shelter provider for unaccompanied children.
- Lost funding has rarely come back quickly. Only about one in ten Severe cuts in FY2014 to FY2016 recovered within three years.

## What the script does

All of the analysis is in one script, hhs_defunding_script.R. It has 32 numbered parts (part 0 to part 31), grouped into seven stages.

1. **Stage A, parts 0 to 14 (TAGGS analysis).** I read the yearly HHS TAGGS summary reports for FY2013 to FY2025 and remove the mandatory programs. I measure what a normal funding cut looked like in FY2014 to FY2019, and then I sort every program-year into one of the three tiers.
2. **Stage B, part 15 (program lookup).** The terminated grants file only has award numbers, so I use the USAspending award files to find the program number (the Assistance Listing Number, or ALN) of each terminated grant. I also read the COVID-19 disaster emergency fund codes for each award.
3. **Stage C, parts 16 and 17 (tiers against terminations).** I compare the tiers with the terminated grants, first by HHS division and then by program.
4. **Stage D, parts 18 and 19 (summary charts).** I draw charts of the main findings and of the terminated grants, including when they were ended, how they were ended and who received them.
5. **Stage E, parts 20 to 24 (models).** I fit logistic regression models (glm with a binomial family) to test whether a program's funding change predicted which programs lost grants in 2025. I also test seven cut points, move the Moderate and Severe lines to five different places, refit the simplest model with lower minimum program sizes, and apply the same model to every year from FY2015 to FY2025.
6. **Stage F, parts 25 to 27 (planning advice).** I test whether funding came back after large cuts, which other funding patterns lined up with the 2025 terminations, and how much of each terminated grant was still unspent.
7. **Stage G, parts 28 to 31 (grant-level information).** I compare the terminated money with each program's yearly total, show how HHS ended the grants, sort the grants by the reasons the government gave for ending them, check the pandemic-era grants against federal COVID-19 funding codes, sort recipients by type, and test whether a single grant in a large program was more likely to be terminated than a grant in a small one.

## How the terminated grants are sorted by stated reason (part 30)

Each grant's title is checked against the words used in the documents that directed the 2025 terminations. A grant that matches more than one reason is counted once, in the first group below.

1. **Pandemic-era funding.** CDC grants ended from March 24 to 31, 2025, the week of the CDC's termination notices, and grants whose titles name COVID-19 or a pandemic relief law. USAspending shows that 403 of the 404 CDC notice-week grants carried COVID-19 emergency money.
2. **Diversity, equity and inclusion (DEI).** Titles that use the executive orders' own words, or related words that NIH applied under its DEI category, including the names of NIH diversity training programs such as RISE, MARC and PRIDE.
3. **Gender identity, vaccine hesitancy or China.** These are NIH's other termination categories. The gender identity group also counts titles that name LGBTQIA+ people, such as "men who have sex with men" (MSM or GBMSM), "trans women," "sexual orientation" and "Two-Spirit." "Trans" is matched only when a word about people follows it, so scientific terms such as "trans-ancestry" are not counted.
4. **Concerns about one shelter provider.** ACF grants to one provider of shelter for unaccompanied children, whose placements HHS stopped in March 2025 after concerns raised in a Justice Department lawsuit.
5. **No match in the grant title.** Everything else. The script splits this group into NIH research on HIV or AIDS, other NIH research and grants from other agencies.

These groups rely on grant titles, so they are approximate. Counting LGBTQIA+ health research under gender identity, and the shelter provider's grants under HHS's own statement, are judgment calls that the report explains.

## Data

The large data files are not stored in this repository, so you need to download them yourself. Before you run the script, put each file in the folder described below.

| Folder | What goes in it | Where to get it |
|---|---|---|
| data/TAGGS/ | taggs_2013.csv through taggs_2025.csv, one file for each fiscal year | HHS TAGGS, Assistance Listings Summary Report (taggs.hhs.gov) |
| data/terminated/ | hhs_terminated_grants.csv, which I cleaned from the HHS terminated grants PDF | HHS TAGGS, HHS Grants Terminated list |
| data/usaspending/ | The unzipped FY2023 to FY2026 HHS assistance files (file names containing "Assistance_Full") | USAspending.gov, Award Data Archive, with the agency set to Department of Health and Human Services, the award type set to Financial Assistance and the file type set to Full |

The TAGGS and USAspending folders are listed in .gitignore because the USAspending files are too large for GitHub.

## How to run the code

1. Install R (I used R 4.6.1) and RStudio.
2. Install the four packages that the script uses. You only need to do this once.

   ```r
   install.packages(c('tidyverse', 'janitor', 'fs', 'ggtext'))
   ```

3. Open the project folder in RStudio, so that the folder paths above start from the project folder.
4. Open hhs_defunding_script.R and run the whole script from top to bottom. It takes a few minutes, mostly because the USAspending files are large.

The script creates data/clean/ and output/ if they do not exist. It saves its tables in data/clean/ and its charts in output/. You do not need an API key.

## Where each figure in the report comes from

| Report figure | File in output/ |
|---|---|
| Figure 1 | baseline_cut_histogram.png |
| Figure 2 | terminations_by_month.png |
| Figure 3 | severe_share_by_year.png |
| Figure 4 | tier_mix_terminated.png |
| Figure 5 | top_terminated_programs.png |
| Figure 6 | model_regression_results.png |
| Figure 7 | model_funding_change_curve.png |
| Figure 8 | model_cut_points.png |
| Figure 9 | model_previous_years.png |
| Figure 10 | warning_signs_2025.png |
| Figure 11 | size_check.png |
| Figure 12 | terminated_share_of_program_total.png |
| Figure 13 | spent_vs_unspent.png |
| Figure 14 | unspent_share_per_grant.png |
| Figure 15 | terminated_grant_reasons.png |
| Figure 16 | terminations_by_recipient.png |
| Figure 17 | termination_types.png |
| Figure A1 | model_minimum_check.png |
| Figure A2 | model_tier_lines.png |
| Figure A3 | tier_shares_by_year.png |
| Figure A4 | words_in_uncategorized_grants.png |

The numbers quoted in the report come from the tables in data/clean/. The most useful ones are model_fit.csv (the regression results), model_cut_points.csv, model_previous_years.csv, size_check_by_group.csv, terminated_grant_reason_groups.csv, without_pandemic_reasons.csv, unmatched_grant_groups.csv and covid_funding_check.csv.

## Key choices and limits

- I removed the mandatory programs (Medicaid, Medicare and CHIP), because their spending follows eligibility rules instead of yearly funding decisions.
- A program must have received at least $1 million in the prior year to be rated, which keeps tiny programs from producing huge percentages. Appendix A of the report shows that lowering this minimum does not change the result.
- Category 3 (Severe) means a cut larger than the 90th percentile of normal cuts in FY2014 to FY2019 (65%), or a drop to $0 or below. Category 2 (Moderate) means a cut larger than the 75th percentile (29%). Appendix B tests four other pairs of percentiles.
- The main test uses the change from FY2023 to FY2024, the last full year a nonprofit could have seen before the terminations began. The FY2025 change is used only as a check, and FY2025 figures are provisional.
- The terminated grants list runs through December 2025 and does not include HRSA, ACL or IHS grants. It drops grants once they are reinstated, and it never shows subawards that reach nonprofits through states and counties.
- Before 2025 there is no list of terminated grants, so for earlier years I use the closest outcome that TAGGS records, a Severe cut.
- The terminated dollars are unspent balances (unliquidated obligations), so they cannot be compared directly with one year's funding.
- The models describe what happened in 2025. They cannot say which programs or grants will be cut next.
- I use HHS's own termination list rather than DOGE's published list, because GAO could not verify most of DOGE's reported savings (GAO-26-108615).
