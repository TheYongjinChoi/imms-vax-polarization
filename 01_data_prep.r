# ==============================================================
# 01_data_prep.R
# Input   : IMMS Data Weighted 190126.sav, vaxAgeReq_new.csv
# Output  : df.imms, missing_pct
# ==============================================================


# ── 1. Load and recode ────────────────────────────────────────

df.imms <- read_sav("IMMS Data Weighted 190126.sav") |>
  mutate(
    year = 2025,
    set  = "IMMS",

    # VCI: original scale (1–5; DK coded as 3)
    vcImp = recode(VCI1, "1=1; 2=2; 3=4; 4=5; 98=3; 99=NA"),
    vcChd = recode(VCI2, "1=1; 2=2; 3=4; 4=5; 98=3; 99=NA"),
    vcSaf = recode(VCI3, "1=1; 2=2; 3=4; 4=5; 98=3; 99=NA"),
    vcEff = recode(VCI4, "1=1; 2=2; 3=4; 4=5; 98=3; 99=NA"),
    vcRel = recode(VCI5, "1=1; 2=2; 3=4; 4=5; 98=3; 99=NA"),

    # VCI: centred scale (-2 to 2; DK = 0)
    vcImp_re = recode(VCI1, "1=2; 2=1; 3=-1; 4=-2; 98=0; 99=NA"),
    vcChd_re = recode(VCI2, "1=2; 2=1; 3=-1; 4=-2; 98=0; 99=NA"),
    vcSaf_re = recode(VCI3, "1=2; 2=1; 3=-1; 4=-2; 98=0; 99=NA"),
    vcEff_re = recode(VCI4, "1=2; 2=1; 3=-1; 4=-2; 98=0; 99=NA"),
    vcRel_re = recode(VCI5, "1=2; 2=1; 3=-1; 4=-2; 98=0; 99=NA"),

    # VCI: composite index (mean of 4 items, excl. compatibility)
    vci = rowMeans(
      across(c(vcImp_re, vcChd_re, vcSaf_re, vcEff_re)),
      na.rm = TRUE
    ),

    # VCI: 4-point reversed scale
    vcImp4_re = recode(VCI1, "1=4; 2=3; 3=2; 4=1; 98:99=NA"),
    vcChd4_re = recode(VCI2, "1=4; 2=3; 3=2; 4=1; 98:99=NA"),
    vcSaf4_re = recode(VCI3, "1=4; 2=3; 3=2; 4=1; 98:99=NA"),
    vcEff4_re = recode(VCI4, "1=4; 2=3; 3=2; 4=1; 98:99=NA"),
    vcRel4_re = recode(VCI5, "1=4; 2=3; 3=2; 4=1; 98:99=NA"),

    # VCI: binary (agree vs. disagree/DK)
    vcImp2 = as.integer(recode(VCI1, "1:2=1; 3:98=0; 99=NA")),
    vcChd2 = as.integer(recode(VCI2, "1:2=1; 3:98=0; 99=NA")),
    vcSaf2 = as.integer(recode(VCI3, "1:2=1; 3:98=0; 99=NA")),
    vcEff2 = as.integer(recode(VCI4, "1:2=1; 3:98=0; 99=NA")),
    vcRel2 = as.integer(recode(VCI5, "1:2=1; 3:98=0; 99=NA")),

    # VCI: binary (strongly agree only)
    vcImp2_sa = recode(VCI1, "1=1; 2:98=0; 99=NA"),
    vcChd2_sa = recode(VCI2, "1=1; 2:98=0; 99=NA"),
    vcSaf2_sa = recode(VCI3, "1=1; 2:98=0; 99=NA"),
    vcEff2_sa = recode(VCI4, "1=1; 2:98=0; 99=NA"),
    vcRel2_sa = recode(VCI5, "1=1; 2:98=0; 99=NA"),

    # Vaccine acceptance
    va1   = recode(U1, "1:2=0; 3=1; 99=NA"),
    va1_3 = recode(U1, "1=1; 2=2; 3=3; 99=NA"),

    # Child characteristics
    nChd         = C0,
    chdAgeGap    = CHILD_AGE_2 - CHILD_AGE_1,
    youngestChd  = recode(CHILD_AGE_1,   "0=0; 1=1; 2=2; 3=3; 4=4; 5:17=5; 98:99=NA"),
    youngestChd_m = recode(CHILD_AGE_1_MONTHS, "0:12=0; 13:24=1; 25:36=2; 37:48=3; 48:900=4; 999=NA"),

    # Vaccination status (raw; eligibility applied after schedule merge)
    # 1 = vaccinated, 0 = not vaccinated
    vxBCG   = recode(V1_1, "1=1; 2=0; -1=NA; 98:99=NA"),
    vxPolio = recode(V2_1, "1=1; 2=0; -1=NA; 98:99=NA"),
    vxDTP   = recode(V5_1, "1=1; 2=0; -1=NA; 98:99=NA"),
    vxMMR   = recode(V7_1, "1=1; 2=0; -1=NA; 98:99=NA"),
    vxHPV   = recode(V9_1, "1=1; 2=0; -1=NA; 98:99=NA"),
    vxMMR2  = recode(V7_1, "1=0; 2=1; -1=NA; 98:99=NA"),

    # BeSD: social norms and experience
    soHCW      = recode(B3,  "1=1; 2=0; 97:99=NA"),
    normFam    = recode(B6,  "1=0; 2=1; 97:99=NA"),
    normRel    = recode(B7,  "1=0; 2=1; 97:99=NA"),
    normCom    = recode(B8,  "1=0; 2=1; 97:99=NA"),
    expContact = recode(B9,  "1=0; 2=1; 97:99=NA"),
    expSatis   = recode(B17, "1:2=2; 3=1; 4=0; 97:99=NA"),

    # Political orientation (convert to numeric first)
    T5_2    = as.numeric(as.character(T5_2)),
    T5_3    = as.numeric(as.character(T5_3)),
    # Progressive-conservative: 0 = progressive, 1 = conservative
    poRight  = recode(T5_2, "1:3=0; 4:6=1; 97:99=NA"),
    poRight3 = recode(T5_2, "1:2=0; 3:4=1; 5:6=2; 97:99=NA"),
    poRight6 = recode(T5_2, "1=1; 2=2; 3=3; 4=4; 5=5; 6=6; 97:99=NA"),
    # Libertarian-authoritarian: 0 = libertarian, 1 = authoritarian
    poAuth   = recode(T5_3, "1:3=0; 4:6=1; 97:99=NA"),
    poAuth3  = recode(T5_3, "1:2=0; 3:4=1; 5:6=2; 97:99=NA"),
    poAuth6  = recode(T5_3, "1=1; 2=2; 3=3; 4=4; 5=5; 6=6; 97:99=NA"),
    # Government approval
    poGov = recode(T5_5, "1:3=1; 4:6=0; 97:99=NA"),

    # Trust
    trGovComm = recode(T_T1_5, "1:2=1; 3:4=0; 97:99=NA"),
    trHCP     = recode(T_T2_8, "1:2=1; 3:4=0; 97:99=NA"),
    trInternet = recode(T_T1_6, "1=0; 2=1; 3=2; 4=3; 97:99=NA"),
    trPress   = recode(T_T1_3, "1:2=0; 3:4=1; 97:99=NA"),
    trTV      = recode(T_T1_1, "1:2=0; 3:4=1; 97:99=NA"),
    sns = as.numeric(if_any(
      c(T_T3_1, T_T3_2, T_T3_3, T_T3_4, T_T3_5, T_T3_6, T_T3_7, T_T3_8),
      ~ !.x %in% c(98, 99) & .x %in% c(1, 2)
    )),

    # Demographics
    # female: 0 = other, 1 = female (question differs by country group)
    female = case_when(
      COUNTRY %in% c(1:5, 7:12, 19:20) ~
        ifelse(S2A == 2, 1, ifelse(S2A %in% c(1, 97:99), 0, NA)),
      COUNTRY %in% setdiff(1:23, c(1:5, 7:12, 19:20)) ~
        ifelse(S2B == 2, 1, ifelse(S2B %in% c(1, 3, 4, 97:99), 0, NA)),
      TRUE ~ NA
    ),
    age    = recode(S3_RECODE, "1:2=0; 3=1; 4:5=2; 98:99=NA"), # 0=18–34, 1=35–44, 2=45+
    edu    = recode(S4, "1:3=0; 4:6=1; 7:99=NA"),               # 0=primary or below, 1=secondary+
    income = recode(S9, "1:2=0; 3:5=1; 6:99=NA"),               # 0=basic needs or below, 1=basic goods+
    job    = recode(S5, "1:2=0; 3:6=1; 99=NA"),                  # 0=employed, 1=other
    rel    = recode(religion_RECODE, "8=0; 1=1; 2=2; 3:7=3; 9=3; 10=NA"),
                                                                  # 0=none, 1=Christian/Catholic, 2=Islam, 3=other
    havRel   = recode(religion_RECODE, "8=0; 1:9=1; 10=NA"),
    rural    = recode(S13, "1=0; 2=1; 3=2; 99=NA"),              # 0=urban, 1=peri-urban, 2=rural
    immigrant = recode(S12, "1:2=0; 3:4=1; 7:99=NA")            # 0=born in country, 1=immigrant
  )


# ── 2. Country and region labels ──────────────────────────────

code_to_country <- c(
  "1"="Chad", "2"="DR Congo", "3"="Egypt", "4"="Ethiopia",
  "5"="Ghana", "6"="Indonesia", "7"="Kenya", "8"="Nigeria",
  "9"="Philippines", "10"="Senegal", "11"="South Africa",
  "12"="South Sudan", "13"="UK", "14"="Canada", "15"="France",
  "16"="Japan", "17"="Netherlands", "18"="Romania",
  "19"="Republic of Korea", "20"="Türkiye",
  "21"="USA", "22"="Brazil", "23"="Mexico"
)

code_to_abbr <- c(
  "1"="TCD", "2"="COD", "3"="EGY", "4"="ETH", "5"="GHA",
  "6"="IDN", "7"="KEN", "8"="NGA", "9"="PHL", "10"="SEN",
  "11"="ZAF", "12"="SSD", "13"="GBR", "14"="CAN", "15"="FRA",
  "16"="JPN", "17"="NLD", "18"="ROU", "19"="KOR", "20"="TUR",
  "21"="USA", "22"="BRA", "23"="MEX"
)

code_to_region <- c(
  "225"="Ontario", "226"="Quebec", "227"="British Columbia",
  "228"="Alberta", "229"="Manitoba", "230"="Saskatchewan",
  "231"="Atlantic Provinces", "232"="Northern Territories"
)

df.imms$ctryTxt  <- ""
df.imms$ctryAbb  <- ""
df.imms$regionTxt <- ""

for (code in names(code_to_country)) {
  df.imms$ctryTxt[df.imms$COUNTRY == as.numeric(code)]  <- code_to_country[[code]]
  df.imms$ctryAbb[df.imms$COUNTRY == as.numeric(code)]  <- code_to_abbr[[code]]
}
for (code in names(code_to_region)) {
  df.imms$regionTxt[df.imms$ADM2 == as.numeric(code)] <- code_to_region[[code]]
}


# ── 3. WHO region ─────────────────────────────────────────────

who_map <- tribble(
  ~ctryAbb, ~whoRegion,
  "TCD", "Africa",  "COD", "Africa",  "EGY", "Africa",
  "ETH", "Africa",  "GHA", "Africa",  "IDN", "Asia",
  "KEN", "Africa",  "NGA", "Africa",  "PHL", "Asia",
  "SEN", "Africa",  "ZAF", "Africa",  "SSD", "Africa",
  "GBR", "Europe",  "CAN", "America", "FRA", "Europe",
  "JPN", "Asia",    "NLD", "Europe",  "ROU", "Europe",
  "KOR", "Asia",    "TUR", "Europe",  # Turkey classified under WHO EURO
  "USA", "America", "BRA", "America", "MEX", "America"
)

df.imms <- df.imms |> left_join(who_map, by = "ctryAbb")


# ── 4. Country lists ──────────────────────────────────────────

# Full analytic sample (21 countries)
clist1 <- c(
  # Africa
  "Chad", "DR Congo", "Ghana", "Kenya", "Nigeria",
  "Senegal", "South Africa", "South Sudan",
  # Asia
  "Indonesia", "Japan", "Philippines", "Republic of Korea",
  # Europe
  "France", "Netherlands", "Romania", "Türkiye", "UK",
  # Americas
  "Brazil", "Canada", "Mexico", "USA"
)

# Sensitivity sample (excl. DR Congo, South Sudan, Mexico)
clist2 <- c(
  # Africa
  "Chad", "Ghana", "Kenya", "Nigeria", "Senegal", "South Africa",
  # Asia
  "Indonesia", "Japan", "Philippines", "Republic of Korea",
  # Europe
  "France", "Netherlands", "Romania", "Türkiye", "UK",
  # Americas
  "Canada", "USA"
)

df.imms <- df.imms |> filter(ctryTxt %in% clist1)


# ── 5. Vaccination schedule ───────────────────────────────────

vaxSchedule <- read.csv("vaxAgeReq_new.csv") |>
  mutate(
    ctry_region = ifelse(ctryTxt == "Canada",
                         paste0(ctryAbb, "_", regionTxt),
                         ctryAbb)
  ) |>
  select(-ctryTxt, -ctryAbb, -regionTxt)

df.imms <- df.imms |>
  mutate(
    ctry_region = ifelse(ctryTxt == "Canada",
                         paste0(ctryAbb, "_", regionTxt),
                         ctryAbb)
  ) |>
  left_join(vaxSchedule, by = "ctry_region") |>
  mutate(
    # Eligibility: 1 = child has reached scheduled age, 0 = not yet / not recommended
    req_BCG   = case_when(ageBCG == 999 ~ 0, CHILD_AGE_1_MONTHS >= ageBCG ~ 1,   TRUE ~ 0),
    req_Polio = case_when(agePolio == 999 ~ 0, CHILD_AGE_1_MONTHS >= agePolio ~ 1, TRUE ~ 0),
    req_DTP   = case_when(ageDTP == 999 ~ 0, CHILD_AGE_1_MONTHS >= ageDTP ~ 1,   TRUE ~ 0),
    req_MMR   = case_when(ageMMR == 999 ~ 0, CHILD_AGE_1_MONTHS >= ageMMR ~ 1,   TRUE ~ 0),
    # HPV eligibility depends on child sex (C1_1: 0 = male, 1 = female)
    req_HPV = case_when(
      C1_1 == 0 & ageHPV_M == 999 ~ 0,
      C1_1 == 1 & ageHPV_F == 999 ~ 0,
      C1_1 == 0 & CHILD_AGE_1 >= ageHPV_M ~ 1,
      C1_1 == 1 & CHILD_AGE_1 >= ageHPV_F ~ 1,
      TRUE ~ 0
    ),
    # Vaccination status conditional on eligibility (NA if not eligible)
    vxBCG   = case_when(req_BCG == 0 ~ NA_real_,   req_BCG == 1 & V1_1 == 1 ~ 1, req_BCG == 1 & V1_1 == 2 ~ 0,   TRUE ~ NA_real_),
    vxPolio = case_when(req_Polio == 0 ~ NA_real_, req_Polio == 1 & V2_1 == 1 ~ 1, req_Polio == 1 & V2_1 == 2 ~ 0, TRUE ~ NA_real_),
    vxDTP   = case_when(req_DTP == 0 ~ NA_real_,   req_DTP == 1 & V5_1 == 1 ~ 1, req_DTP == 1 & V5_1 == 2 ~ 0,   TRUE ~ NA_real_),
    vxMMR   = case_when(req_MMR == 0 ~ NA_real_,   req_MMR == 1 & V7_1 == 1 ~ 1, req_MMR == 1 & V7_1 == 2 ~ 0,   TRUE ~ NA_real_),
    vxHPV   = case_when(req_HPV == 0 ~ NA_real_,   req_HPV == 1 & V9_1 == 1 ~ 1, req_HPV == 1 & V9_1 == 2 ~ 0,   TRUE ~ NA_real_)
  )


# ── 6. Missing data diagnostics ───────────────────────────────

vars_missing <- c(
  "vcImp", "vcChd", "vcSaf", "vcEff", "vcRel",
  "trGovComm", "poRight3", "poAuth3",
  "female", "rural", "age", "edu", "income", "job"
)

df_unimputed <- df.imms |>
  select(ctryTxt, all_of(vars_missing))

# Little's MCAR test
mcar_test(df_unimputed)

# Total records with at least one missing value
df_unimputed |>
  filter(if_any(all_of(vars_missing), is.na)) |>
  summarise(n_missing = n())

# Country-level missing percentages
missing_pct <- df_unimputed |>
  group_by(ctryTxt) |>
  summarise(
    across(all_of(vars_missing), ~ round(mean(is.na(.)) * 100, 2)),
    total_missing = sum(!complete.cases(across(all_of(vars_missing))))
  )

missing_pct