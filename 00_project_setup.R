# 00_project_setup.R

# 1. Load Libraries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, DBI, RPostgres, scales, ipumsr,readxl,usmap,
               gghighlight,styler,Hmisc,zoo,ggrepel)

# 2. Database Connection
con <- dbConnect(
  RPostgres::Postgres(),
  dbname = 'pr_labor_proj',
  host = "localhost",
  port = 5432,
  user = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASSWORD")
)

# Load base tables
data_prcs <- tbl(con, "data_prcs")
data_acs <- tbl(con, "data_acs") 
# Exclude 2020 ACS due to well-documented
# pandemic-related collection and response issues.
data_acs_clean <- data_acs %>%
  filter(YEAR != 2020)
data_hist <- tbl(con, "data_acs_decennial")

# 3. Custom Plotting Theme
my_theme <- theme_bw() +
  theme(plot.title = element_text(size = 18, face = "bold"),
        plot.subtitle = element_text(size = 14, color = "grey30"),
        legend.position = "bottom",
        legend.title = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        legend.text = element_text(size = 14),
        plot.caption = element_text(size = 10, color = "grey50", hjust = 1)
  )

# Common vertical lines for important years
important_years_lines <- geom_vline(
  xintercept = c(2006, 2008, 2015, 2017, 2020), 
  linetype = "dotted", 
  color = "red"
)

# =====================================================
# STANDARD ANALYSIS DATASET
# =====================================================

mapped_workers_db <- data_acs_clean %>%
  filter(
    AGE >= 16,
    EMPSTAT == 1,
    GQ != 3
  ) %>%
  mutate(
    # Create a boolean flag for PR status to split the data later
    is_pr = case_when(HISPAN == 2 |
                        HISPAND == 200 | ANCESTR1 == 261 ~ TRUE, TRUE ~ FALSE),
    
    # Map Industries
    ind_sector = case_when(
      IND1990 >= 10 & IND1990 <= 32 ~ "Ag, Forestry, Fish & Hunt",
      IND1990 >= 40 & IND1990 <= 50 ~ "Mining, Quarry, Oil/Gas",
      IND1990 >= 450 & IND1990 <= 472 ~ "Utilities",
      IND1990 == 60 ~ "Construction",
      IND1990 >= 100 & IND1990 <= 392 ~ "Manufacturing",
      IND1990 >= 500 & IND1990 <= 571 ~ "Wholesale Trade",
      (IND1990 >= 580 &
         IND1990 <= 691) & IND1990 != 641 ~ "Retail Trade",
      IND1990 >= 400 &
        IND1990 <= 432 ~ "Transport & Warehousing",
      IND1990 >= 440 &
        IND1990 <= 442 ~ "Information",
      # Maps 1990 Communications here
      IND1990 >= 700 & IND1990 <= 711 ~ "Finance & Insurance",
      IND1990 == 712 ~ "Real Estate & Leasing",
      IND1990 == 841 |
        (IND1990 >= 881 & IND1990 <= 893) ~ "Prof, Sci, & Tech Svcs",
      IND1990 >= 721 &
        IND1990 <= 741 ~ "Admin, Support, & Waste Mgmt",
      IND1990 >= 842 & IND1990 <= 860 ~ "Educational Svcs",
      (IND1990 >= 812 &
         IND1990 <= 840) |
        (IND1990 >= 861 & IND1990 <= 873) ~ "Health & Social Asst",
      IND1990 >= 800 &
        IND1990 <= 810 ~ "Arts, Entertain, & Rec",
      IND1990 %in% c(641, 762, 770) ~ "Accom & Food Svcs",
      IND1990 %in% c(750, 751, 752, 761, 771, 772, 
                     781, 791) ~ "Other Svcs (excl. Pub Admin)",
      IND1990 >= 900 & IND1990 <= 932 ~ "Public Admin",
      IND1990 >= 940 & IND1990 <= 960 ~ "Military",
      TRUE ~ "Unclassified / NILF"
    ),
    
    # Map Occupations
    occ_cat1 = case_when(
      (OCC2010 >= 10 &
         OCC2010 <= 960) |
        (OCC2010 >= 2600 &
           OCC2010 <= 2960) ~ "Mgmt, Bus, Entertain & Media",
      OCC2010 >= 1000 & OCC2010 <= 1965 ~ "STEM",
      (OCC2010 >= 2000 &
         OCC2010 <= 2550) |
        (OCC2010 >= 4300 &
           OCC2010 <= 4650) ~ "Educ, Comm & Social Svcs",
      OCC2010 >= 3000 & OCC2010 <= 3655 ~ "Health & Medical",
      (OCC2010 >= 3700 &
         OCC2010 <= 3955) |
        (OCC2010 >= 9000 &
           OCC2010 <= 9420) ~ "Law Enf & Transport",
      OCC2010 >= 4000 &
        OCC2010 <= 4250 ~ "Food, Maint, Bldg & Grounds",
      OCC2010 >= 4700 & OCC2010 <= 4965 ~ "Sales & Related",
      OCC2010 >= 5000 &
        OCC2010 <= 5940 ~ "Admin & Office Support",
      OCC2010 >= 6005 &
        OCC2010 <= 7630 ~ "Nat Res, Const & Maint",
      (OCC2010 >= 7700 &
         OCC2010 <= 8965) |
        (OCC2010 >= 9500 &
           OCC2010 <= 9750) ~ "Prod & Material Moving",
      OCC2010 >= 9800 & OCC2010 <= 9830 ~ "Military",
      OCC2010 %in% c(9920, 9999) ~ "Unclassified",
      TRUE ~ "Unclassified"
    ), 
    # Map AI vulnerable occupaitons 
    ai_vuln = case_when(
      OCC2010 %in% c(10,20,110,120,150,160,430,540, 565, 630, 650, 700, 735,740,
                     800, 910,1005, 1006, 1007, 1010, 1020, 1050,1105, 1106, 1400,
                     1430, 1460, 1530,1965, 2825,3510, 3655,4830, 4850, 
                     4940, 2145, 5100, 5110, 5120, 5160, 5240, 5400,
                     5520, 5600, 5700, 5840, 5860) ~ "AI Vulnerable",
      OCC2010 %in% c(9920, 9999) ~ "Unclassified",
      TRUE ~ "Not AI Vulnerable"
    ),
    ai_vul_grp = case_when(
      OCC2010 %in% c(10,20,110,120,150,160,430) ~ "Management",
      OCC2010 %in% c(540, 565, 630, 650, 700, 735,740) ~ "Business Operations",
      OCC2010 %in% c(800, 910) ~ "Financial Specialists",
      OCC2010 %in% c(1005, 1006, 1007, 1010, 1020, 1050,
                     1105, 1106, 1400, 1430, 1460, 1530,
                     1965) ~ "STEM",
      OCC2010 %in% c(2825) ~ "Entertainment and Media",
      OCC2010 %in% c(3510, 3655) ~ "Health Care",
      OCC2010 %in% c(4830, 4850, 4940) ~ "Sales and Related",
      OCC2010 %in% c(2145, 5100, 5110, 5120, 5160, 5240, 5400,
                     5520, 5600, 5700, 5840, 5860) ~ "Admin & Office Support",
      OCC2010 %in% c(9920, 9999) ~ "Unclassified",
      TRUE ~ "Not AI Vulnerable"
    )
  )

pr_workers_db <- mapped_workers_db %>%
  filter(is_pr)

# 4. Reusable Function for LFPR Calculation
calculate_lfpr <- function(db_tbl, pr_filter = FALSE, grp_vars = NULL) {
  
  # Base filtering (includes GQ != 3 to remove institutionalized pop)
  q <- db_tbl %>%
    filter(AGE >= 16, EMPSTAT != 0, !(EMPSTATD %in% 13:15), GQ != 3)
  
  # Toggle PR filter
  if (pr_filter) {
    q <- q %>% filter(HISPAN == 2 | HISPAND == 200 | ANCESTR1 == 261)
  }
  
  # Apply dynamic grouping if demographic variables are provided
  if (!is.null(grp_vars)) {
    q <- q %>% group_by(across(all_of(c("YEAR", grp_vars))))
  } else {
    q <- q %>% group_by(YEAR)
  }
  
  # Calculate metrics
  q %>%
    summarise(
      total_pop = sum(ifelse(EMPSTAT %in% c(1, 2, 3), PERWT, 0), na.rm = TRUE),
      in_labfor = sum(ifelse(EMPSTAT %in% c(1, 2), PERWT, 0), na.rm = TRUE),
      out_labfor = sum(ifelse(EMPSTAT == 3, PERWT, 0), na.rm = TRUE),
      unemp = sum(ifelse(EMPSTAT == 2, PERWT, 0), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    collect() %>%
    mutate(
      labfor_rate = (in_labfor / total_pop) * 100,
      out_labfor_pct = (out_labfor / total_pop) * 100,
      unemp_rate = (unemp / in_labfor) * 100,
      etop_ratio = (in_labfor - unemp) / total_pop * 100
    ) 
}

# Define age standard weights (You will need to compute these based on your total data_acs pool)
# Example weights based on a hypothetical standard population distribution:
standard_weights <- tibble(
  age_bucket = c("16-24", "25-54", "55+"),
  std_weight = c(0.15, 0.55, 0.30) 
)

calculate_age_adjusted_lfpr <- function(db_tbl, ...) {
  db_tbl %>%
    # Use the same base filters as your original function
    filter(..., AGE >= 16, EMPSTAT != 0, !(EMPSTATD %in% 13:15), GQ != 3) %>%
    mutate(
      age_bucket = case_when(
        AGE >= 16 & AGE <= 24 ~ "16-24",
        AGE >= 25 & AGE <= 54 ~ "25-54",
        AGE >= 55 ~ "55+"
      )
    ) %>%
    # Group by YEAR and age_bucket
    group_by(YEAR, age_bucket) %>%
    summarise(
      total_pop = sum(ifelse(EMPSTAT %in% c(1, 2, 3), PERWT, 0), na.rm = TRUE),
      in_labfor = sum(ifelse(EMPSTAT %in% c(1, 2), PERWT, 0), na.rm = TRUE),
      out_labfor = sum(ifelse(EMPSTAT == 3, PERWT, 0), na.rm = TRUE),
      unemp = sum(ifelse(EMPSTAT == 2, PERWT, 0), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    
    collect() %>%
    
    # Perform the age adjustment locally
    mutate(age_specific_lfpr = in_labfor / total_pop,
           age_specific_etop = (in_labfor - unemp) / total_pop
           ) %>%
    
    left_join(standard_weights, by = "age_bucket") %>%
    
    group_by(YEAR) %>%
    summarise(
      crude_lfpr = (sum(in_labfor) / sum(total_pop)) * 100,
      crude_etop = (sum(in_labfor - unemp) / sum(total_pop)) * 100,
      crude_unemp = (sum(unemp) / sum(in_labfor)) * 100,
      
      adjusted_lfpr = sum(age_specific_lfpr * std_weight) * 100,
      adjusted_etop = sum(age_specific_etop * std_weight) * 100,
      .groups = "drop"
    )
}

# Custom Reusable Function for Poverty Calculation
calculate_poverty_rate <- function(db_tbl, pr_filter = FALSE, grp_vars = NULL) {
  
  # Base filtering: Remove 0, which represents N/A or institutionalized pop not in the poverty universe in IPUMS
  q <- db_tbl %>%
    filter(POVERTY != 0)
  
  # Toggle PR filter[cite: 1]
  if (pr_filter) {
    q <- q %>% filter(HISPAN == 2 | HISPAND == 200 | ANCESTR1 == 261)
  }
  
  # Apply dynamic grouping if demographic variables are provided[cite: 1]
  if (!is.null(grp_vars)) {
    q <- q %>% group_by(across(all_of(c("YEAR", grp_vars))))
  } else {
    q <- q %>% group_by(YEAR)
  }
  
  # Calculate metrics using person weight (PERWT)[cite: 1]
  q %>%
    summarise(
      total_pop_poverty_universe = sum(PERWT, na.rm = TRUE),
      # In IPUMS, POVERTY < 100 means the person's family income is below the poverty threshold
      in_poverty = sum(ifelse(POVERTY < 100, PERWT, 0), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      poverty_rate = (in_poverty / total_pop_poverty_universe) * 100
    ) %>%
    collect()
}
