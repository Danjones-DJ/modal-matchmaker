# Libs --------------------------------------------------------------------
pacman::p_load(tidyverse, RColorBrewer, skimr)

options(scipen = 999)

# Unis of Choice ----------------------------------------------------------
UCL.ID <- c(
  "10003270",  # Imperial College London
  "10007774",  # University of Oxford
  "10007788",  # University of Cambridge
  "10007784",  # University College London
  "10003645",  # King's College London
  "10007790",  # University of Edinburgh
  "10007798",  # University of Manchester
  "10007786",  # University of Bristol
  "10004063",  # London School of Economics & Political Science
  "10007163",  # University of Warwick
  "10006840",  # University of Birmingham
  "10007794",  # University of Glasgow
  "10007795",  # University of Leeds
  "10007158",  # University of Southampton 
  "10007157",  # University of Sheffield
  "10007143",  # Durham University
  "10007154",  # University of Nottingham
  "10007775",  # Queen Mary and Westfield College, University of London
  "10007803",  # University of St Andrews
  "10007850",  # University of Bath
  "10007799",  # University of Newcastle Upon Tyne
  "10006842",  # University of Liverpool
  "10007792",  # University of Exeter
  "10007768", # Lancs
  "10007167",  # University of York
  "10007814",  # Cardiff University
  "10007802", # reading
  "10007805", # Strathclyde
  "10007806", # Sussex
  "10005343",  # The Queen's University of Belfast
  "10004113",  # Loughborough University
  "10000961",  # Brunel University
  "10007780"   # School of Oriental and African Studies
)

# Load --------------------------------------------------------------------
kc_raw = read_csv("KISCOURSE.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
inst_raw = read_csv("INSTITUTION.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID) 
sal_raw = read_csv("GOSALARY.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
tariff_raw = read_csv("TARIFF.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
joblist_raw = read_csv("JOBLIST.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
nss_raw = read_csv("NSS.csv") %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01")
kisaim_lookup <- read_csv("KISAIM.csv") %>% janitor::clean_names()

# Set-up Data -------------------------------------------------------------

## Selecting
inst = inst_raw %>%
  select(legal_name, provaddress, pubukprn)

kc = kc_raw %>%
  select(pubukprn, kismode, kiscourseid, title, kisaimcode, crseurl) 

kc <- kc %>%
  left_join(
    kisaim_lookup
  ) %>% 
  rename(
    degreetype = kisaimlabel
  )

nss = nss_raw %>%
  select(pubukprn, kiscourseid, kismode, nsssbj, nsspop, starts_with("t"))

salary = sal_raw
joblist = joblist_raw
tariff = tariff_raw 
# View(joblist)
# Salary First ------------------------------------------------------------

## Get fill info 
SalaryProvider = salary %>%
  group_by(pubukprn) %>%
  summarise(
    provMedian = weighted.mean(goinstmed, gosalpop, na.rm=TRUE),
    provLowerQ = weighted.mean(goinstlq, gosalpop, na.rm=TRUE),
    provUpperQ = weighted.mean(goinstuq, gosalpop, na.rm=TRUE)
  )

SalaryClean = salary %>%
  group_by(pubukprn, kiscourseid) %>%
  summarise(
    medianSalary = weighted.mean(goinstmed, gosalpop, na.rm=TRUE),
    lowerQSalary = weighted.mean(goinstlq, gosalpop, na.rm=TRUE),
    upperQSalary = weighted.mean(goinstuq, gosalpop, na.rm=TRUE)
  )

## Merge
SalaryMerged = salary %>%
  left_join(SalaryClean, by = c("pubukprn", "kiscourseid")) %>%
  left_join(SalaryProvider, by = "pubukprn")

## Fill
SalaryFinal = SalaryMerged %>%
  mutate(
    medianSalary = if_else(is.na(medianSalary), provMedian, medianSalary),
    lowerQSalary = if_else(is.na(lowerQSalary), provLowerQ, lowerQSalary),
    upperQSalary = if_else(is.na(upperQSalary), provUpperQ, upperQSalary)
  ) %>%
  select(pubukprn, kiscourseid, medianSalary, lowerQSalary, upperQSalary) %>%
  mutate(
    medianSalary = signif(medianSalary, 3), 
    lowerQSalary = signif(lowerQSalary, 3), 
    upperQSalary = signif(upperQSalary, 3)
  ) %>% 
  group_by(pubukprn, kiscourseid) %>%
  summarise(
    medianSalary = signif(mean(medianSalary), 3), 
    lowerQSalary = signif(mean(lowerQSalary), 3), 
    upperQSalary = signif(mean(upperQSalary), 3)
  )

# View(SalaryFinal)
## SalaryClean now has 1 row per degree. Ready to be joined

# Joblist Second ----------------------------------------------------------

JoblistClean = joblist %>%
  pivot_wider(
    id_cols = c(pubukprn, kiscourseid, comsbj),
    names_from = job,
    values_from = perc,
    values_fill = 0,
    names_prefix = "JOB_"
  ) %>%
  group_by(pubukprn, kiscourseid) %>%
  summarise(across(starts_with("JOB_"), sum)) %>%
  mutate(totalCount = rowSums(across(starts_with("JOB_")))) %>% 
  mutate(across(starts_with("JOB_"), ~ round((.x / totalCount) * 100)),1)

# View(JoblistClean)


## JoblistClean now has 1 row per degree and is ready to be joined.


# Tariff Third ------------------------------------------------------------

tariff2 = tariff %>%
  select(pubukprn, kiscourseid, mytarsbj = tarsbj, t001, t048, t064, t080, t096, 
         t112, t128, t144, t160, t176, t192, t208, t224, t240) %>%
  group_by(pubukprn, kiscourseid) %>%
  summarise(across(starts_with("t"), sum)) %>%
  mutate(totalCount = rowSums(across(starts_with("t")))) %>% 
  mutate(across(starts_with("t"), ~ round((.x / totalCount) * 100)),1) %>% select(-totalCount, -"1")


tariff3 = tariff2 %>%
  rename(
    `None` = t001,
    `EEE`  = t048,
    `DDE`  = t064,
    `CDD`  = t080,
    `CCC`  = t096,
    `BBC`  = t112,
    `ABB`  = t128,
    `AAA`  = t144,
    `A*A*A` = t160,
    `A*A*A*E` = t176,
    `A*A*A*C` = t192,
    `A*A*A*A` = t208,
    `A*A*A*A*` = t224,
    `A*A*A*A*E` = t240
  )


# View(tariff3)


testingData2 = kc %>%
  left_join(inst) %>%
  left_join(tariff3) %>%
  left_join(JoblistClean)


# View(testingData2)
# names(testingData2)
# View(testingData2)

write_csv(testingData2, "testingData2.csv")

