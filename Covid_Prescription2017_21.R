
#Effects of COVID-19 Pandemic on the Prescribing of Medications Commonly Used By Medicare Beneficiaries with Physical Disabilities.#

# Remove all objects from the environment
rm(list = ls())

# Load necessary packages
library(dplyr)
library(haven)   # for writing Stata .dta files
library(readr)   # for fast CSV reading
library(writexl) # for exporting Excel
library(ggplot2)
library(fixest)    # for fixed-effects regressions 
library(broom)     # to tidy model results
library(modelsummary)
#install.packages("openxlsx")
library(openxlsx)
#install.packages("officer")
#install.packages("flextable")
library(officer)
library(flextable)

#Creating the dataset from each year's raw data 
#------------------------------------2017-----------------------------------------#

# 1. Import CSV
df <- read_csv("D:/COVID and Medicare prescription drug use/Data/Provider and Drug/2017/Medicare_Part_D_Prescribers_by_Provider_and_Drug_Dataset_2017.csv")

#See variables
names(df)

# 2. Add year column
df <- df %>%
  mutate(year = 2017)

# 3. See year
table(df$year)

# 4. Collapse: sum tot_clms and tot_drug_cst by prscrbr_npi, brnd_name, year
df_collapsed <- df %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(
    Tot_Clms = sum(Tot_Clms, na.rm = TRUE),
    Tot_Drug_Cst = sum(Tot_Drug_Cst, na.rm = TRUE),
    .groups = "drop"
  )

# 5. Drop duplicate prescribers by Prscrbr_NPI
df_prs <- df %>% distinct(Prscrbr_NPI, .keep_all = TRUE)

#See variables
names(df)

# 6. Keep only selected columns
df_selected <- df_prs %>%
  select(Prscrbr_NPI, Prscrbr_Last_Org_Name, Prscrbr_First_Name, Prscrbr_City,Prscrbr_State_Abrvtn, Prscrbr_State_FIPS, Prscrbr_Type,                      Prscrbr_Type_Src, year)

# 1:m merge by Prscrbr_NPI
merged_df <- df_selected %>%
  left_join(df_collapsed, by = "Prscrbr_NPI")  # left join 


# Drop and rename year.x 
names(merged_df)
merged_df <- merged_df %>% select(-year.y)
merged_df <- merged_df %>% rename(year = year.x)

# --------------------------------------------------------
# Flag for drugs that are used for physical disability 
# --------------------------------------------------------
disability_drugs <- c(
  "Abobotulinumtoxina","Armodafinil","Baclofen","Carbidopa",
  "Carbidopa/Levodopa","Carbidopa/Levodopa/Entacapone","Casimersen",
  "Cladribine","Cyproheptadine Hcl","Dantrolene Sodium","Deflazacort",
  "Dimethyl Fumarate","Diroximel Fumarate","Eteplirsen","Fingolimod Hcl",
  "Gabapentin","Gabapentin Enacarbil","Glatiramer Acetate","Golodirsen",
  "Incobotulinumtoxina","Interferon Beta-1b","Levodopa","Memantine Hcl",
  "Midodrine Hcl","Modafinil","Ocrelizumab","Onabotulinumtoxina","Pregabalin",
  "Siponimod","Teriflunomide","Tizanidine Hcl"
)

df <- df %>%
  mutate(physical_disability = if_else(Gnrc_Name %in% disability_drugs, 1, 0))

names(df)
table(df$physical_disability)

# ---------------------------
# Medication limits
# ---------------------------
limit_meds <- c("Dysport","Armodafinil","Nuvigil","Gabapentin","Neurontin",
                "Gralise","Horizant","Xeomin","Memantine Hcl","Memantine Hcl Er",
                "Namenda","Namenda Xr","Modafinil","Provigil","Botox",
                "Lyrica","Lyrica Cr","Pregabalin","Pregabalin Er")


df <- df %>%
  mutate(limit_med = if_else(Brnd_Name %in% limit_meds, 1, 0))

# ---------------------------
# Specialty limits
# ---------------------------
limit_specialties <- c("Neurology",
                       "Neuromusculoskeletal Medicine, Sports Medicine",
                       "Physical Medicine & Rehabilitation",
                       "Physical Medicine and Rehabilitation",
                       "Rehabilitation Practitioner")

df <- df %>%
  mutate(limit_specialty = if_else(Prscrbr_Type %in% limit_specialties, 1, 0))

# ---------------------------
# Adjustment for misclassified cases
# ---------------------------
df <- df %>%
  mutate(physical_disability = if_else(limit_med == 1 & limit_specialty == 0, 0, physical_disability))

table(df$physical_disability)

# ---------------------------
# Collapse by NPI, drug, year (only disability drugs)
# ---------------------------
names(df)

df_collapsed2 <- df %>%
  filter(physical_disability == 1) %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")


# ---------------------------
# Merge with  merged_df
# ---------------------------
names(merged_df)

merged_df2 <- df_collapsed2 %>%
  inner_join(merged_df, by = c("Prscrbr_NPI", "Brnd_Name", "year"))

physician_df <- merged_df2 %>%
  select(-Brnd_Name) %>%
  distinct(Prscrbr_NPI, .keep_all = TRUE)

merged_df2 <- merged_df2 %>% select(-Tot_Clms.y)
merged_df2 <- merged_df2 %>% rename(Tot_Clms = Tot_Clms.x)

disability_drug_df <- merged_df2 %>%
  group_by(Prscrbr_NPI, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")

# Merge 
final_df_2017 <- disability_drug_df %>%
  inner_join(physician_df, by = c("Prscrbr_NPI", "year"))


names(final_df_2017)
final_df_2017 <- final_df_2017 %>% select(-c(Tot_Clms.y,Tot_Clms.x))

# Save final data for 2017
write_dta(final_df_2017, "D:/COVID and Medicare prescription drug use/Data/Provider and Drug/Clean data/disability_drug_2017.dta")

# Clear everything else
rm(list = setdiff(ls(), "final_df_2017"))
# Confirm only 'final_df_2017' is left
ls()


#------------------------------------2018-----------------------------------------#

# 1. Import CSV
df <- read_csv("D:/COVID and Medicare prescription drug use/Data/Provider and Drug/2018/Medicare_Part_D_Prescribers_by_Provider_and_Drug_2018.csv")

#See variables
names(df)

# 2. Add year column
df <- df %>%
  mutate(year = 2018)

# 3. See year
table(df$year)

# 4. Collapse: sum tot_clms and tot_drug_cst by prscrbr_npi, brnd_name, year
df_collapsed <- df %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(
    Tot_Clms = sum(Tot_Clms, na.rm = TRUE),
    Tot_Drug_Cst = sum(Tot_Drug_Cst, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Drop duplicate prescribers by Prscrbr_NPI
df_prs <- df %>% distinct(Prscrbr_NPI, .keep_all = TRUE)

#See variables
names(df)

# 6. Keep only selected columns
df_selected <- df_prs %>%
  select(Prscrbr_NPI, Prscrbr_Last_Org_Name, Prscrbr_First_Name, Prscrbr_City,Prscrbr_State_Abrvtn, Prscrbr_State_FIPS, Prscrbr_Type,                      Prscrbr_Type_Src, year)

# 1:m merge by Prscrbr_NPI
merged_df <- df_selected %>%
  left_join(df_collapsed, by = "Prscrbr_NPI")  # left join 


# Drop and rename year.x 
names(merged_df)
merged_df <- merged_df %>% select(-year.y)
merged_df <- merged_df %>% rename(year = year.x)

# --------------------------------------------------------
# Flag for drugs that are used for physical disability 
# --------------------------------------------------------

disability_drugs <- c(
  "Abobotulinumtoxina","Armodafinil","Baclofen","Carbidopa",
  "Carbidopa/Levodopa","Carbidopa/Levodopa/Entacapone","Casimersen",
  "Cladribine","Cyproheptadine Hcl","Dantrolene Sodium","Deflazacort",
  "Dimethyl Fumarate","Diroximel Fumarate","Eteplirsen","Fingolimod Hcl",
  "Gabapentin","Gabapentin Enacarbil","Glatiramer Acetate","Golodirsen",
  "Incobotulinumtoxina","Interferon Beta-1b","Levodopa","Memantine Hcl",
  "Midodrine Hcl","Modafinil","Ocrelizumab","Onabotulinumtoxina","Pregabalin",
  "Siponimod","Teriflunomide","Tizanidine Hcl"
)

df <- df %>%
  mutate(physical_disability = if_else(Gnrc_Name %in% disability_drugs, 1, 0))

names(df)
table(df$physical_disability)

# ---------------------------
# Medication limits
# ---------------------------
limit_meds <- c("Dysport","Armodafinil","Nuvigil","Gabapentin","Neurontin",
                "Gralise","Horizant","Xeomin","Memantine Hcl","Memantine Hcl Er",
                "Namenda","Namenda Xr","Modafinil","Provigil","Botox",
                "Lyrica","Lyrica Cr","Pregabalin","Pregabalin Er")


df <- df %>%
  mutate(limit_med = if_else(Brnd_Name %in% limit_meds, 1, 0))

# ---------------------------
# Specialty limits
# ---------------------------
limit_specialties <- c("Neurology",
                       "Neuromusculoskeletal Medicine, Sports Medicine",
                       "Physical Medicine & Rehabilitation",
                       "Physical Medicine and Rehabilitation",
                       "Rehabilitation Practitioner")

df <- df %>%
  mutate(limit_specialty = if_else(Prscrbr_Type %in% limit_specialties, 1, 0))

# ---------------------------
# Adjustment for misclassified cases
# ---------------------------
df <- df %>%
  mutate(physical_disability = if_else(limit_med == 1 & limit_specialty == 0, 0, physical_disability))

table(df$physical_disability)

# ---------------------------
# Collapse by NPI, drug, year (only disability drugs)
# ---------------------------
names(df)

df_collapsed2 <- df %>%
  filter(physical_disability == 1) %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")


# ---------------------------
# Merge with merged_df
# ---------------------------
names(merged_df)

merged_df2 <- df_collapsed2 %>%
  inner_join(merged_df, by = c("Prscrbr_NPI", "Brnd_Name", "year"))

physician_df <- merged_df2 %>%
  select(-Brnd_Name) %>%
  distinct(Prscrbr_NPI, .keep_all = TRUE)

merged_df2 <- merged_df2 %>% select(-Tot_Clms.y)
merged_df2 <- merged_df2 %>% rename(Tot_Clms = Tot_Clms.x)

disability_drug_df <- merged_df2 %>%
  group_by(Prscrbr_NPI, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")

# Merge 
final_df_2018 <- disability_drug_df %>%
  inner_join(physician_df, by = c("Prscrbr_NPI", "year"))


names(final_df_2018)
final_df_2018 <- final_df_2018 %>% select(-c(Tot_Clms.y,Tot_Clms.x))

# Save final data for 2018
write_dta(final_df_2018, "D:/COVID and Medicare prescription drug use/Data/Provider and Drug/Clean data/disability_drug_2018.dta")

# Clear everything else
rm(list = setdiff(ls(), c("final_df_2017", "final_df_2018")))

# Confirm
ls()


#------------------------------------2019-----------------------------------------#

# 1. Import CSV
df <- read_csv("D:/COVID and Medicare prescription drug use/Data/Provider and Drug/2019/Medicare_Part_D_Prescribers_by_Provider_and_Drug_2019.csv")

#See variables
names(df)

# 2. Add year column
df <- df %>%
  mutate(year = 2019)

# 3. See year
table(df$year)

# 4. Collapse: sum tot_clms and tot_drug_cst by prscrbr_npi, brnd_name, year
df_collapsed <- df %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(
    Tot_Clms = sum(Tot_Clms, na.rm = TRUE),
    Tot_Drug_Cst = sum(Tot_Drug_Cst, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Drop duplicate prescribers by Prscrbr_NPI
df_prs <- df %>% distinct(Prscrbr_NPI, .keep_all = TRUE)

#See variables
names(df)

# 6. Keep only selected columns
df_selected <- df_prs %>%
  select(Prscrbr_NPI, Prscrbr_Last_Org_Name, Prscrbr_First_Name, Prscrbr_City,Prscrbr_State_Abrvtn, Prscrbr_State_FIPS, Prscrbr_Type,                      Prscrbr_Type_Src, year)

# 1:m merge by Prscrbr_NPI
merged_df <- df_selected %>%
  left_join(df_collapsed, by = "Prscrbr_NPI")  # left join 


# Drop and rename year.x 
names(merged_df)
merged_df <- merged_df %>% select(-year.y)
merged_df <- merged_df %>% rename(year = year.x)

# --------------------------------------------------------
# Flag for drugs that are used for physical disability 
# --------------------------------------------------------

disability_drugs <- c(
  "Abobotulinumtoxina","Armodafinil","Baclofen","Carbidopa",
  "Carbidopa/Levodopa","Carbidopa/Levodopa/Entacapone","Casimersen",
  "Cladribine","Cyproheptadine Hcl","Dantrolene Sodium","Deflazacort",
  "Dimethyl Fumarate","Diroximel Fumarate","Eteplirsen","Fingolimod Hcl",
  "Gabapentin","Gabapentin Enacarbil","Glatiramer Acetate","Golodirsen",
  "Incobotulinumtoxina","Interferon Beta-1b","Levodopa","Memantine Hcl",
  "Midodrine Hcl","Modafinil","Ocrelizumab","Onabotulinumtoxina","Pregabalin",
  "Siponimod","Teriflunomide","Tizanidine Hcl"
)

df <- df %>%
  mutate(physical_disability = if_else(Gnrc_Name %in% disability_drugs, 1, 0))

names(df)
table(df$physical_disability)

# ---------------------------
# Medication limits
# ---------------------------
limit_meds <- c("Dysport","Armodafinil","Nuvigil","Gabapentin","Neurontin",
                "Gralise","Horizant","Xeomin","Memantine Hcl","Memantine Hcl Er",
                "Namenda","Namenda Xr","Modafinil","Provigil","Botox",
                "Lyrica","Lyrica Cr","Pregabalin","Pregabalin Er")


df <- df %>%
  mutate(limit_med = if_else(Brnd_Name %in% limit_meds, 1, 0))

# ---------------------------
# Specialty limits
# ---------------------------
limit_specialties <- c("Neurology",
                       "Neuromusculoskeletal Medicine, Sports Medicine",
                       "Physical Medicine & Rehabilitation",
                       "Physical Medicine and Rehabilitation",
                       "Rehabilitation Practitioner")

df <- df %>%
  mutate(limit_specialty = if_else(Prscrbr_Type %in% limit_specialties, 1, 0))

# ---------------------------
# Adjustment for misclassified cases
# ---------------------------
df <- df %>%
  mutate(physical_disability = if_else(limit_med == 1 & limit_specialty == 0, 0, physical_disability))

table(df$physical_disability)

# ---------------------------
# Collapse by NPI, drug, year (only disability drugs)
# ---------------------------
names(df)

df_collapsed2 <- df %>%
  filter(physical_disability == 1) %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")


# ---------------------------
# Merge with merged_df
# ---------------------------
names(merged_df)

merged_df2 <- df_collapsed2 %>%
  inner_join(merged_df, by = c("Prscrbr_NPI", "Brnd_Name", "year"))

physician_df <- merged_df2 %>%
  select(-Brnd_Name) %>%
  distinct(Prscrbr_NPI, .keep_all = TRUE)

merged_df2 <- merged_df2 %>% select(-Tot_Clms.y)
merged_df2 <- merged_df2 %>% rename(Tot_Clms = Tot_Clms.x)

disability_drug_df <- merged_df2 %>%
  group_by(Prscrbr_NPI, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")

# Merge 
final_df_2019 <- disability_drug_df %>%
  inner_join(physician_df, by = c("Prscrbr_NPI", "year"))


names(final_df_2019)
final_df_2019 <- final_df_2019 %>% select(-c(Tot_Clms.y,Tot_Clms.x))

# Save final data for 2019
write_dta(final_df_2019, "D:/COVID and Medicare prescription drug use/Data/Provider and Drug/Clean data/disability_drug_2019.dta")

# Clear everything else
rm(list = setdiff(ls(), c("final_df_2017", "final_df_2018", "final_df_2019")))
# Confirm 
ls()

#------------------------------------2020-----------------------------------------#

# 1. Import CSV
df <- read_csv("D:/COVID and Medicare prescription drug use/Data/Provider and Drug/2020/Medicare_Part_D_Prescribers_by_Provider_and_Drug_2020.csv")

#See variables
names(df)

# 2. Add year column
df <- df %>%
  mutate(year = 2020)

# 3. See year
table(df$year)

# 4. Collapse: sum tot_clms and tot_drug_cst by prscrbr_npi, brnd_name, year
df_collapsed <- df %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(
    Tot_Clms = sum(Tot_Clms, na.rm = TRUE),
    Tot_Drug_Cst = sum(Tot_Drug_Cst, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Drop duplicate prescribers by Prscrbr_NPI
df_prs <- df %>% distinct(Prscrbr_NPI, .keep_all = TRUE)

#See variables
names(df)

# 6. Keep only selected columns
df_selected <- df_prs %>%
  select(Prscrbr_NPI, Prscrbr_Last_Org_Name, Prscrbr_First_Name, Prscrbr_City,Prscrbr_State_Abrvtn, Prscrbr_State_FIPS, Prscrbr_Type,                      Prscrbr_Type_Src, year)

# 1:m merge by Prscrbr_NPI
merged_df <- df_selected %>%
  left_join(df_collapsed, by = "Prscrbr_NPI")  # left join


# Drop and rename year.x 
names(merged_df)
merged_df <- merged_df %>% select(-year.y)
merged_df <- merged_df %>% rename(year = year.x)

# --------------------------------------------------------
# Flag for drugs that are used for physical disability 
# --------------------------------------------------------

disability_drugs <- c(
  "Abobotulinumtoxina","Armodafinil","Baclofen","Carbidopa",
  "Carbidopa/Levodopa","Carbidopa/Levodopa/Entacapone","Casimersen",
  "Cladribine","Cyproheptadine Hcl","Dantrolene Sodium","Deflazacort",
  "Dimethyl Fumarate","Diroximel Fumarate","Eteplirsen","Fingolimod Hcl",
  "Gabapentin","Gabapentin Enacarbil","Glatiramer Acetate","Golodirsen",
  "Incobotulinumtoxina","Interferon Beta-1b","Levodopa","Memantine Hcl",
  "Midodrine Hcl","Modafinil","Ocrelizumab","Onabotulinumtoxina","Pregabalin",
  "Siponimod","Teriflunomide","Tizanidine Hcl"
)

df <- df %>%
  mutate(physical_disability = if_else(Gnrc_Name %in% disability_drugs, 1, 0))

names(df)
table(df$physical_disability)

# ---------------------------
# Medication limits
# ---------------------------
limit_meds <- c("Dysport","Armodafinil","Nuvigil","Gabapentin","Neurontin",
                "Gralise","Horizant","Xeomin","Memantine Hcl","Memantine Hcl Er",
                "Namenda","Namenda Xr","Modafinil","Provigil","Botox",
                "Lyrica","Lyrica Cr","Pregabalin","Pregabalin Er")


df <- df %>%
  mutate(limit_med = if_else(Brnd_Name %in% limit_meds, 1, 0))

# ---------------------------
# Specialty limits
# ---------------------------
limit_specialties <- c("Neurology",
                       "Neuromusculoskeletal Medicine, Sports Medicine",
                       "Physical Medicine & Rehabilitation",
                       "Physical Medicine and Rehabilitation",
                       "Rehabilitation Practitioner")

df <- df %>%
  mutate(limit_specialty = if_else(Prscrbr_Type %in% limit_specialties, 1, 0))

# ---------------------------
# Adjustment for misclassified cases
# ---------------------------
df <- df %>%
  mutate(physical_disability = if_else(limit_med == 1 & limit_specialty == 0, 0, physical_disability))

table(df$physical_disability)

# ---------------------------
# Collapse by NPI, drug, year (only disability drugs)
# ---------------------------
names(df)

df_collapsed2 <- df %>%
  filter(physical_disability == 1) %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")


# ---------------------------
# Merge with merged_df
# ---------------------------
names(merged_df)

merged_df2 <- df_collapsed2 %>%
  inner_join(merged_df, by = c("Prscrbr_NPI", "Brnd_Name", "year"))

physician_df <- merged_df2 %>%
  select(-Brnd_Name) %>%
  distinct(Prscrbr_NPI, .keep_all = TRUE)

merged_df2 <- merged_df2 %>% select(-Tot_Clms.y)
merged_df2 <- merged_df2 %>% rename(Tot_Clms = Tot_Clms.x)

disability_drug_df <- merged_df2 %>%
  group_by(Prscrbr_NPI, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")

# Merge 
final_df_2020 <- disability_drug_df %>%
  inner_join(physician_df, by = c("Prscrbr_NPI", "year"))


names(final_df_2020)
final_df_2020 <- final_df_2020 %>% select(-c(Tot_Clms.y,Tot_Clms.x))

# Save final data for 2020
write_dta(final_df_2020, "D:/COVID and Medicare prescription drug use/Data/Provider and Drug/Clean data/disability_drug_2020.dta")

# Clear everything else
rm(list = setdiff(ls(), c("final_df_2017", "final_df_2018", "final_df_2019", "final_df_2020")))
# Confirm 
ls()


#------------------------------------2021-----------------------------------------#

# 1. Import CSV
df <- read_csv("D:/COVID and Medicare prescription drug use/Data/Provider and Drug/2021/Medicare_Part_D_Prescribers_by_Provider_and_Drug_2021.csv")

#See variables
names(df)

# 2. Add year column
df <- df %>%
  mutate(year = 2021)

# 3. See year
table(df$year)

# 4. Collapse: sum tot_clms and tot_drug_cst by prscrbr_npi, brnd_name, year
df_collapsed <- df %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(
    Tot_Clms = sum(Tot_Clms, na.rm = TRUE),
    Tot_Drug_Cst = sum(Tot_Drug_Cst, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Drop duplicate prescribers by Prscrbr_NPI
df_prs <- df %>% distinct(Prscrbr_NPI, .keep_all = TRUE)

#See variables
names(df)

# 6. Keep only selected columns
df_selected <- df_prs %>%
  select(Prscrbr_NPI, Prscrbr_Last_Org_Name, Prscrbr_First_Name, Prscrbr_City,Prscrbr_State_Abrvtn, Prscrbr_State_FIPS, Prscrbr_Type,                      Prscrbr_Type_Src, year)

# 1:m merge by Prscrbr_NPI
merged_df <- df_selected %>%
  left_join(df_collapsed, by = "Prscrbr_NPI")  # left join


# Drop and rename year.x 
names(merged_df)
merged_df <- merged_df %>% select(-year.y)
merged_df <- merged_df %>% rename(year = year.x)

# --------------------------------------------------------
# Flag for drugs that are used for physical disability 
# --------------------------------------------------------

disability_drugs <- c(
  "Abobotulinumtoxina","Armodafinil","Baclofen","Carbidopa",
  "Carbidopa/Levodopa","Carbidopa/Levodopa/Entacapone","Casimersen",
  "Cladribine","Cyproheptadine Hcl","Dantrolene Sodium","Deflazacort",
  "Dimethyl Fumarate","Diroximel Fumarate","Eteplirsen","Fingolimod Hcl",
  "Gabapentin","Gabapentin Enacarbil","Glatiramer Acetate","Golodirsen",
  "Incobotulinumtoxina","Interferon Beta-1b","Levodopa","Memantine Hcl",
  "Midodrine Hcl","Modafinil","Ocrelizumab","Onabotulinumtoxina","Pregabalin",
  "Siponimod","Teriflunomide","Tizanidine Hcl"
)

df <- df %>%
  mutate(physical_disability = if_else(Gnrc_Name %in% disability_drugs, 1, 0))

names(df)
table(df$physical_disability)

# ---------------------------
# Medication limits
# ---------------------------
limit_meds <- c("Dysport","Armodafinil","Nuvigil","Gabapentin","Neurontin",
                "Gralise","Horizant","Xeomin","Memantine Hcl","Memantine Hcl Er",
                "Namenda","Namenda Xr","Modafinil","Provigil","Botox",
                "Lyrica","Lyrica Cr","Pregabalin","Pregabalin Er")


df <- df %>%
  mutate(limit_med = if_else(Brnd_Name %in% limit_meds, 1, 0))

# ---------------------------
# Specialty limits
# ---------------------------
limit_specialties <- c("Neurology",
                       "Neuromusculoskeletal Medicine, Sports Medicine",
                       "Physical Medicine & Rehabilitation",
                       "Physical Medicine and Rehabilitation",
                       "Rehabilitation Practitioner")

df <- df %>%
  mutate(limit_specialty = if_else(Prscrbr_Type %in% limit_specialties, 1, 0))

# ---------------------------
# Adjustment for misclassified cases
# ---------------------------
df <- df %>%
  mutate(physical_disability = if_else(limit_med == 1 & limit_specialty == 0, 0, physical_disability))

table(df$physical_disability)

# ---------------------------
# Collapse by NPI, drug, year (only disability drugs)
# ---------------------------
names(df)

df_collapsed2 <- df %>%
  filter(physical_disability == 1) %>%
  group_by(Prscrbr_NPI, Brnd_Name, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")


# ---------------------------
# Merge with merged_df
# ---------------------------
names(merged_df)

merged_df2 <- df_collapsed2 %>%
  inner_join(merged_df, by = c("Prscrbr_NPI", "Brnd_Name", "year"))

physician_df <- merged_df2 %>%
  select(-Brnd_Name) %>%
  distinct(Prscrbr_NPI, .keep_all = TRUE)

merged_df2 <- merged_df2 %>% select(-Tot_Clms.y)
merged_df2 <- merged_df2 %>% rename(Tot_Clms = Tot_Clms.x)

disability_drug_df <- merged_df2 %>%
  group_by(Prscrbr_NPI, year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")

# Merge 
final_df_2021 <- disability_drug_df %>%
  inner_join(physician_df, by = c("Prscrbr_NPI", "year"))


names(final_df_2021)
final_df_2021 <- final_df_2021 %>% select(-c(Tot_Clms.y,Tot_Clms.x))

# Save final data for 2021
write_dta(final_df_2021, "D:/COVID and Medicare prescription drug use/Data/Provider and Drug/Clean data/disability_drug_2021.dta")

# Clear everything else
rm(list = setdiff(ls(), c("final_df_2017", "final_df_2018", "final_df_2019", "final_df_2020", "final_df_2021")))

# Confirm 
ls()

#Combine all years
disability_drug_2017_2021 <- bind_rows(final_df_2017, final_df_2018, final_df_2019, final_df_2020, final_df_2021)

# Save final data for 2017-2021
write_dta(disability_drug_2017_2021, "D:/COVID and Medicare prescription drug use/Data/Provider and Drug/Clean data/disability_drug_2017_2021.dta")


#rm(list = setdiff(ls(), "disability_drug_2017_2021"))

#-------------------------Analyses-----------------------------#

#Read the final data 2017-2021
df <- read_dta("D:/COVID and Medicare prescription drug use/Data/Provider and Drug/Clean data/disability_drug_2017_2021.dta")


#Fig 1 Trend in prescription drugs commonly used by Medicare beneficiaries with physical disabilities

table(df$year)
names(df)

trend_df <- df %>%
  group_by(year) %>%
  summarise(Tot_Clms = sum(Tot_Clms, na.rm = TRUE), .groups = "drop")

trend_df <- trend_df %>%
  mutate(tot_clms_per = Tot_Clms / 1e6)

# Trend Plot
ggplot(trend_df, aes(x = year, y = tot_clms_per)) +
  geom_line(color = "maroon") +              # connected line
  geom_point(shape = 16, color = "maroon") + # 
  geom_vline(xintercept = 2020, linetype = "dashed") + # vertical line
  scale_x_continuous(breaks = 2017:2021) +   # (2017 (1) 2021)
  scale_y_continuous(breaks = seq(16, 18, 0.5)) + #(16 (0.5) 18)
  labs(
    x = "Year",
    y = "Prescription Use (in millions)"
  ) +
  theme_bw() +  # 
  theme(
    plot.background = element_rect(fill = "gray95"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


# Trend Plot (tried another one)
ggplot(trend_df, aes(x = year, y = tot_clms_per)) +
  geom_line(color = "#800000", size = 1.2) +       
  geom_point(color = "#800000", size = 3) +        
  geom_vline(xintercept = 2020, linetype = "dashed", color = "black") +
  scale_x_continuous(breaks = 2017:2021) +
  scale_y_continuous(breaks = seq(16, 18, 0.5),
                     expand = expansion(mult = c(0.01, 0.05))) +
  labs(
    x = "Year",
    y = "Prescription Use (in millions)",
    title = "Prescription Use Over Time (2017–2021)"
  ) +
  theme_minimal(base_size = 14) + 
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()  
  )

# ---------------------------
# Create post indicator
# ---------------------------
df <- df %>%
  mutate(
    post = if_else(year >= 2020, 1, 0)  # post-COVID variable
  )


names(df)
table(df$Prscrbr_State_FIPS)

df$state <- as.factor(df$Prscrbr_State_FIPS)
df$state_num <- as.integer(df$state)
# Drop if state_num > 51 to keep 51 states
df_state_drop <- df %>% filter(state_num <= 51)
nrow(df_state_drop)  

# ---------------------------
# Limit specialty classification
# ---------------------------
df_specialty <- df_state_drop %>%
  mutate(
    limit_specialty = case_when(
      Prscrbr_Type == "Neurology" ~ 1,
      Prscrbr_Type %in% c("Neuromusculoskeletal Medicine, Sports Medicine",
                          "Physical Medicine & Rehabilitation",
                          "Physical Medicine and Rehabilitation",
                          "Rehabilitation Practitioner") ~ 2,
      TRUE ~ 3
    ),
    limit_specialty = factor(limit_specialty,
                             levels = c(1, 2, 3),
                             labels = c("Neurology",
                                        "Physical Medicine and Rehabilitation",
                                        "Other"))
  )

# Tabulate specialty groups 
table(df_specialty$limit_specialty)


#Fig 2 Event study of prescription drugs commonly used by Medicare beneficiaries with physical disabilities

df_specialty <- df_specialty %>%
  mutate(
    event = 2019,
    timeToTreat = year - event,   # difference from event year
    time_covid = factor(timeToTreat,
                        levels = -2:2,    # corresponds to -2,-1,0,1,2
                        labels = c("-2","-1","0","1","2"))
  )
table(df_specialty$time_covid)


names(df_specialty)

model <- feols(
  Tot_Clms ~ i(time_covid, ref = "0") + factor(year) + factor(state) + factor(limit_specialty),
  data = df_specialty
)
summary(model)

iplot(model, main = "Event Study: Prescription use",
      ref.line = 0, xlab = "Year", ylab = "Coefficient Estimate")


# Extract coefficients (only the event-study terms)
plot_data <- broom::tidy(model, conf.int = TRUE) %>%
  filter(grepl("time_covid::", term)) %>%
  mutate(
    time = as.numeric(gsub("time_covid::", "", term)),
    year = 2019 + time
  )

# Add baseline (2019 = 0)
baseline <- tibble(
  term = "baseline",
  estimate = 0,
  conf.low = 0,
  conf.high = 0,
  time = 0,
  year = 2019
)

plot_data <- bind_rows(plot_data, baseline) %>% arrange(year)

# Plot
ggplot(plot_data, aes(x = year, y = estimate)) +
  geom_point(shape = 18, color = "maroon", size = 3) +
  geom_line(color = "maroon") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                width = 0.2, color = "maroon") +
  geom_hline(yintercept = 0, linetype = "solid", color = "grey40") +
  geom_vline(xintercept = 2019, linetype = "dashed") +
  scale_x_continuous(breaks = 2017:2021) +
  labs(
    x = "",
    y = "Prescription use (Coef Estimate)",
    title = "Event Study: Prescription drugs (2019 baseline)"
  ) +
  theme_bw()

#Table 2 Change in total prescription drugs commonly used by Medicare beneficiaries with physical disabilities annually per physician following onset of COVID-19 pandemic.

# Run regression
names(df_specialty)

model1 <- feols(Tot_Clms ~ post + factor(year) + factor(state) + factor(limit_specialty), data = df_specialty)

summary(model1)

# Export 

modelsummary(
  model1,
  output = "Collapse_DID.xlsx",   # Excel, do not like it
  stars = TRUE,
  fmt = 2,
  coef_map = c("post" = "Post"),
  gof_map = c("nobs", "r.squared"),
  add_columns = tibble(`Medication use` = "")
)


tbl1 <- modelsummary(
  model1,
  output = "flextable",   # create flextable object
  stars = TRUE,
  fmt = 2,
  coef_map = c("post" = "Post"),
  gof_map = c("nobs", "r.squared"),
  notes = list("State FE: Yes", "Year FE: Yes")
)

doc <- read_docx() %>%
  body_add_flextable(tbl1)

print(doc, target = "Collapse_DID.docx")


tbl1 <- modelsummary(
  model1,
  output = "flextable",
  coef_map = c("post" = "Post"),
  stars = TRUE,
  fmt = 2
)

# Save to Word
read_docx() %>%
  body_add_flextable(tbl1) %>%
  print(target = "Collapse_DID_full.docx")


#Table 3 Subgroup analyses by specialty

# Subset regressions by specialty (limit_specialty == 1,2,3)

names(df_specialty)

# Check the limit_specialty variable
str(df_specialty$limit_specialty)
table(df_specialty$limit_specialty, useNA = "ifany")


df_sub_group <- df_specialty %>%
  mutate(
    limit_specialty = case_when(
      Prscrbr_Type == "Neurology" ~ 1,
      Prscrbr_Type %in% c("Neuromusculoskeletal Medicine, Sports Medicine",
                          "Physical Medicine & Rehabilitation",
                          "Physical Medicine and Rehabilitation",
                          "Rehabilitation Practitioner") ~ 2,
      TRUE ~ 3
    )
  )

table(df_sub_group$limit_specialty)


df_neuro <- df_sub_group %>% filter(limit_specialty == 1)
length(unique(df_neuro$year))   # 
length(unique(df_neuro$state))  # 

df_pmr <- df_sub_group %>% filter(limit_specialty == 2)
length(unique(df_pmr$year))   # 
length(unique(df_pmr$state))  #

df_other <- df_sub_group %>% filter(limit_specialty == 3)
length(unique(df_other$year))   # 
length(unique(df_other$state))  #


# Neurology (limit_specialty == 1)
model_neuro <- feols(
  Tot_Clms ~ post + factor(year) + factor(state),
  data = df_neuro
)

# Physical Medicine & Rehabilitation (limit_specialty == 2)
model_pmr <- feols(
  Tot_Clms ~ post + factor(year) + factor(state),
  data = df_pmr
)

# Other (limit_specialty == 3)
model_other <- feols(
  Tot_Clms ~ post + factor(year) + factor(state),
  data = df_other
)


# Collect into list
models <- list(
  "Neurology" = model_neuro,
  "Physical Medicine & Rehab" = model_pmr,
  "Other" = model_other
)


tbl2 <- modelsummary(
  models,
  output = "flextable",   # create flextable object
  stars = TRUE,
  fmt = 2,
  coef_map = c("post" = "Post"),
  gof_map = c("nobs", "r.squared")
)

doc <- read_docx() %>%
  body_add_flextable(tbl2)

print(doc, target = "specialty.docx")



tbl2 <- modelsummary(
  models,
  output = "flextable",
  coef_map = c("post" = "Post"),
  stars = TRUE,
  fmt = 2
)

# Save to Word
read_docx() %>%
  body_add_flextable(tbl2) %>%
  print(target = "specialty_full.docx")

