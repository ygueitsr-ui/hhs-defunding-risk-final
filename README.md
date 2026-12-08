# Quantifying Defunding Risk Across HHS Grant Programs

In this project I build a three-tier scale that shows how much an HHS grant program's funding dropped from one year to the next. The tiers are Category 1 (Normal), Category 2 (Moderate), and Category 3 (Severe). I then test the scale against the grants that HHS terminated in 2025.

The project is written for nonprofit leaders. The question I ask is whether a program's yearly funding total can warn you that grants inside that program are being cut.

## What the script does

The script is called hhs_defunding_script.R, and it has three parts.

1. Part A (TAGGS analysis): I read the yearly HHS TAGGS summary reports for FY2013 to FY2025. I measure what a normal funding cut looked like in FY2014 to FY2019, and then I sort every program-year into one of the three tiers.

2. Part B (ALN lookup): The terminated grants file only has award numbers, so I use the USAspending award files to find the program number (the Assistance Listing Number, or ALN) for each terminated grant.

3. Part C (validation): I compare the tiers with the terminated grants, first by HHS division and then by program, to see whether the tiers flagged the programs that lost grants.

## Data

The data files are not included in this repository, so you need to download them yourself. Before you run the script, put each file in the folder described below.

Folder: data/TAGGS/
What goes in it: taggs_2013.csv through taggs_2025.csv, one file for each fiscal year.
Where to get it: HHS TAGGS, Assistance Listings Summary Report (taggs.hhs.gov/ReportsCFDA).

Folder: data/terminated/
What goes in it: hhs_terminated_grants.csv, which I cleaned from the HHS terminated grants PDF.
Where to get it: HHS TAGGS, HHS Grants Terminated list.

Folder: data/usaspending/
What goes in it: The unzipped FY2023 to FY2026 _075_Assistance_Full_ CSV files.
Where to get it: usaspending.gov, Award Data Archive, with the agency set to Department of Health and Human Services, the award type set to Financial Assistance, and the file type set to Full.

The USAspending files are very large, which is why I did not store them on GitHub.

## How to run the code

1. Install the three packages that the script uses. You only need to do this once: install.packages(c('tidyverse', 'janitor', 'fs')).

2. Open the project folder in RStudio, so that the folder paths described above start from the project folder.

3. Open hhs_defunding_script.R and run the whole script from top to bottom. It takes a few minutes, mostly because the USAspending files are so large.

The script saves its tables in data/clean/ and its charts in output/. You do not need an API key.

## Key choices and limits

- I removed the mandatory programs (Medicaid, Medicare, and CHIP), because their spending follows eligibility rules instead of yearly funding decisions.

- A program must have received at least $1 million in the prior year to be included in a percentage change. This keeps tiny programs from producing huge percentages.

- Category 3 means that a program's cut was larger than the 90th percentile of normal cuts in FY2014 to FY2019, or that the program fell to $0 or went net negative. Category 2 means that the cut was larger than the 75th percentile.

- The FY2025 results are provisional, because awards for that year were still being recorded when I downloaded the data.

- The terminated grants list ends in December 2025, and it does not include any HRSA, ACL, or IHS grants.

- The terminated dollars are unliquidated obligations, which means money that was awarded but not yet spent. These amounts cannot be compared directly with one year's obligations.
