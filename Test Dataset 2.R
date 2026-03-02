# Libs --------------------------------------------------------------------
pacman::p_load(tidyverse, RColorBrewer, skimr)

options(scipen = 999)

# Unis of Choice ----------------------------------------------------------
# UCL.ID <- c(
#   "10003270",  # Imperial College London
#   "10007774",  # University of Oxford
#   "10007788",  # University of Cambridge
#   "10007784",  # University College London
#   "10003645",  # King's College London
#   "10007790",  # University of Edinburgh
#   "10007798",  # University of Manchester
#   "10004063",  # London School of Economics & Political Science
#   "10007163",  # University of Warwick
#   "10007158",  # University of Southampton 
#   "10007143",  # Durham University
#   "10007154"  # University of Nottingham
# )

UCL.ID <- c(
  "10007784"  # University College London
)

# Load --------------------------------------------------------------------
kc_raw = read_csv("KISCOURSE.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
inst_raw = read_csv("INSTITUTION.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID) 
sal_raw = read_csv("GOSALARY.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
tariff_raw = read_csv("TARIFF.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
joblist_raw = read_csv("JOBLIST.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01") 
nss_raw = read_csv("NSS.csv") %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01")
sbj_raw = read_csv("SBJ.csv") %>% janitor::clean_names() %>% filter(pubukprn %in% UCL.ID & kismode=="01")


kisaim_lookup <- read_csv("KISAIM.csv") %>% janitor::clean_names()

# Set-up Data -------------------------------------------------------------
View(kc_raw)
names(sal_raw)
## Selecting
inst = inst_raw %>%
  select(legal_name, provaddress, pubukprn)

kc <- kc_raw %>%
  select(pubukprn, kismode, kiscourseid, title, kisaimcode, crseurl) %>%
  left_join(kisaim_lookup) %>% 
  rename(degreetype = kisaimlabel) %>%
  left_join(sbj_raw) %>%
  mutate(SimpleCAH = substr(sbj, 1, 5)) %>%
  select(-sbj) %>%
  drop_na(SimpleCAH) %>%
  group_by(pubukprn, kismode, kiscourseid, title, kisaimcode, crseurl, degreetype) %>%
  summarise(
    SimpleCAH = str_c(unique(SimpleCAH), collapse = "|"),
    .groups = "drop"
  )

nss = nss_raw %>%
  select(pubukprn, kiscourseid, kismode, nsssbj, nsspop, starts_with("t"))

salary = sal_raw
joblist = joblist_raw
tariff = tariff_raw 
# View(joblist)
# Salary First ------------------------------------------------------------


JoblistClean <- joblist %>%
  pivot_wider(
    id_cols = c(pubukprn, kiscourseid),
    names_from = job,
    values_from = perc,
    values_fill = 0,
    values_fn = sum,          # prevent list columns
    names_prefix = "JOB_"
  ) %>%
  group_by(pubukprn, kiscourseid) %>%
  summarise(across(starts_with("JOB_"), sum), .groups = "drop") %>%
  mutate(
    totalCount = rowSums(across(starts_with("JOB_")))
  ) %>%
  mutate(
    across(
      starts_with("JOB_"),
      ~ round((.x / totalCount) * 100, 1)
    )
  )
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
    `AL_None` = t001,
    `AL_EEE`  = t048,
    `AL_DDE`  = t064,
    `AL_CDD`  = t080,
    `AL_CCC`  = t096,
    `AL_BBC`  = t112,
    `AL_ABB`  = t128,
    `AL_AAA`  = t144,
    `AL_A*A*A` = t160,
    `AL_A*A*A*E` = t176,
    `AL_A*A*A*C` = t192,
    `AL_A*A*A*A` = t208,
    `AL_A*A*A*A*` = t224,
    `AL_A*A*A*A*E` = t240
  )


# View(tariff3)


testingData2 = kc %>%
  left_join(inst) %>%
  left_join(tariff3) %>%
  left_join(JoblistClean)


# CAH ---------------------------------------------------------------------
cah_lookup <- tibble::tibble(
  code = c("CAH25", "CAH24", "CAH10", "CAH11", "CAH17", 
           "CAH03", "CAH02", "CAH15", "CAH20", "CAH04", 
           "CAH09", "CAH19", "CAH01", "CAH07", "CAH26", 
           "CAH23", "CAH16", "CAH13", "CAH06", "CAH22", 
           "CAH05"),
  label = c("design, and creative and performing arts", 
            "media, journalism and communications", 
            "engineering and technology", 
            "computing", 
            "business and management", 
            "biological and sport sciences", 
            "subjects allied to medicine", 
            "social sciences", 
            "historical, philosophical and religious studies", 
            "psychology", 
            "mathematical sciences", 
            "language and area studies", 
            "medicine and dentistry", 
            "physical sciences", 
            "geography, earth and environmental studies", 
            "combined and general studies", 
            "law", 
            "architecture, building and planning", 
            "agriculture, food and related studies", 
            "education and teaching", 
            "veterinary sciences")
)

kc_long <- testingData2 %>%
  separate_rows(SimpleCAH, sep = "\\|") %>%
  left_join(cah_lookup, by = c("SimpleCAH" = "code")) %>%
  rename(
    CAH_code = SimpleCAH,
    CAH_label = label
  )

View(kc_long)

write_csv(kc_long, "LongCahData.csv")

