rm(list = ls())

####intro and guide####

#Welcome to the coding file for a research study analysing the corporate delivery of primary care in England.
#All underlying data to this file are published at https://github.com/BenGoodair/gp_takeovers/tree/main/Data
#The code uses curl to pull the data directly from the github page, this a) signposts what data comes from where and b) should make it replicable, depending on dependencies and packages.
#Code used to clean the underlying data is available at https://github.com/BenGoodair/gp_takeovers/blob/main/01.5_manual_downloads.R
#This file is structured with pulling the final master_df, followed by the analyses as per the order of the paper
#Analyses are separated by headings with four hashtages
#The main paper figures are at the top and all appendix analyses are after the APPENDIX header (table 1 in the code relates to table A2 in the appendix)
#Some of the appendix code uses stored local object from the event study code - so often require running the file up to line 1073 each time an appendix item is produced
#Any queries please email b.goodair@lse.ac.uk

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(patchwork)
  library(ggdist)       # half-violin / rain-cloud plots
  library(scales)
  library(did)          # Callaway–Sant'Anna DiD
  library(broom)
  library(glue)
  library(ggrepel)
  library(curl)
  library(gt)
  library(gtsummary)
  library(viridis)
})



# Colour palette: muted, accessible, colourblind-safe
PAL <- c(
  Corporation       = "#1A6FBF",   # blue
  Independent = "#D4622A"    # orange
)

# Annotation colours
COL_CHAIN <- PAL["Corporation"]
COL_IND   <- PAL["Independent"]



# Staff-category palette (5 categories)
PAL_STAFF <- c(
  GP_qualified = "#1A6FBF",
  GP_locum     = "#8EC4E8",
  Nursing      = "#D4622A",
  DPC          = "#EDA96A",
  Admin        = "#6DAD60"
)

# Typography & geometry
BASE_SIZE  <- 9      # Nature single-column text size
AXIS_SIZE  <- 8
STRIP_SIZE <- 8.5
POINT_ALPHA <- 0.22
JITTER_W    <- 0.12
BOX_W       <- 0.40

STAFF_METRICS <- c(
  TOTAL_GP_FTE_PER1K = "Qualified GP FTE\nper 1,000 patients",
  TOTAL_GP_FTE__NOTRAIN_PER1K = "Qualified GP FTE exc trainees\nper 1,000 patients",
  NURSE_PER1K        = "Nursing FTE\nper 1,000 patients"
)

PATIENT_METRICS <- c(
  appointment_good = "Appointment experience\ngood",
  overall_good     = "Overall practice experience\ngood",
  resprate = "Response rate"
)

OWNERSHIP_LEVELS <- names(PAL)

pub_theme <- theme_bw(base_size = 10) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 4)),
    axis.text = element_text(colour = "black"),
    axis.text.y = element_text(face = "bold"),
    strip.background = element_rect(fill = "grey95", colour = NA),
    strip.text = element_text(face = "bold", size = 9),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.spacing = unit(0.9, "lines"),
    plot.margin = margin(5, 5, 5, 5)
  )



master_df <- read_csv(curl("https://raw.githubusercontent.com/BenGoodair/gp_takeovers/refs/heads/main/Final_Data/master_data_GPs_December_2026.csv"))


####table 1####
library(gt)
library(gtsummary)

summary_table <- master_df %>%
  dplyr::select(PRAC_CODE, TOTAL_GP_FTE_PER1K, NURSE_PER1K, QOF_percent, overall_good, appointment_good, ownership_category, Practice_Rurality, Dispensing_Practice, TOTAL_PATIENTS, first_year, index_of_multiple_deprivation_imd_score_weighted_avg) %>%
  dplyr::filter(!is.na(ownership_category))%>%
  dplyr::group_by(PRAC_CODE, ownership_category, Practice_Rurality, Dispensing_Practice)  %>%
  dplyr::summarise(TOTAL_GP_FTE_PER1K = mean(TOTAL_GP_FTE_PER1K, na.rm=T),
                   NURSE_PER1K= mean(NURSE_PER1K, na.rm=T),
                   QOF_percent= mean(as.numeric(QOF_percent), na.rm=T),
                   overall_good= mean(overall_good, na.rm=T),
                   appointment_good= mean(appointment_good, na.rm=T),
                   TOTAL_PATIENTS = mean(TOTAL_PATIENTS, na.rm=T),
                   first_year= mean(first_year, na.rm=T),
                   imd25 = mean(as.numeric(index_of_multiple_deprivation_imd_score_weighted_avg), na.rm=T))%>%
  dplyr::ungroup()%>%
  dplyr::select(TOTAL_GP_FTE_PER1K, NURSE_PER1K, QOF_percent, overall_good, appointment_good, ownership_category, Practice_Rurality, Dispensing_Practice, TOTAL_PATIENTS, imd25) %>%
  tbl_summary(
    by = ownership_category,
    missing = "no",
    type = all_continuous() ~ "continuous2",
    statistic = all_continuous() ~ c(
      "{median}, {IQR}",
      "({min} : {max}), ({p25} : {p75})",   # <-- Q1 and Q3 displayed here
      "{N_nonmiss}"
    ),
    label = list(
      TOTAL_GP_FTE_PER1K ~ "GPs hired per 1k patients (FTE)",
      NURSE_PER1K ~ "Nurses hired per 1k patients (FTE)",
      QOF_percent ~ "Quality Outcome Framework points achieved (%)",
      overall_good ~ "Patient satisfaction (overall, good, %)",
      appointment_good ~ "Patient satisfaction (appointment, good, %)",
      TOTAL_PATIENTS ~ "Total patient list (n)",
      Practice_Rurality ~ "Practice rurality",
      Dispensing_Practice = "Dispensing practice",
      imd25 = "Area deprivation score (higher = more deprived)"    )
  ) %>%
  add_n() %>%
  modify_spanning_header(
    c("stat_1", "stat_2") ~ "**Ownership**"
  ) %>%
  modify_caption("**Table. General practice quality and chartacteristics**") %>%
  modify_header(label = "**Variable**") %>%
  bold_labels()

# Convert the gtsummary table to a gt table to add sub-headers and styling
gt_table <- as_gt(summary_table) %>%
  
  
  # Additional styling for a polished look
  tab_options(
    table.font.names = "Calibri",
    table.font.size = 12,
    row_group.background.color = "#E6E6E6",
    table.border.top.style = "solid",
    table.border.top.width = px(2),
    table.border.top.color = "gray"
  )

gt_table




####Figure 1####
comp_vals <- master_df %>%
  summarise(n = n_distinct(PRAC_CODE))

comp_vals <- master_df %>%
  summarise(n = n_distinct(PRAC_CODE))



comp_vals <- master_df %>%
  dplyr::filter(ownership_category=="Corporation")%>%
  summarise(n = n_distinct(PRAC_CODE))


chain_share_year <- master_df %>%
  #dplyr::filter(PRACTICE_CODE %in% patient_clean$PRACTICE_CODE) %>%
  distinct(PRAC_CODE, year, ownership_category) %>%
  group_by(year) %>%
  summarise(
    n_total = n(),
    n_chain = sum(ownership_category == "Corporation", na.rm = TRUE),
    pct_chain = 100 * n_chain / n_total,
    .groups = "drop"
  ) %>%
  filter(!is.na(pct_chain), year>2012)

# Optional end labels
chain_labels <- chain_share_year %>%
  dplyr::slice(c(1, n())) %>%
  mutate(lbl = sprintf("%.1f%%", pct_chain))

chdata <-  read.csv(curl("https://raw.githubusercontent.com/BenGoodair/gp_takeovers/refs/heads/main/Data/gp_company_data_2.csv"))



cqcref <- read.csv(curl("https://raw.githubusercontent.com/BenGoodair/gp_takeovers/refs/heads/main/Data/cqcref.csv"))

orgs <- cqcref %>%
  left_join(
    chdata,
    by = c("providercompanieshousenumber" = "company_number")
  ) %>%
  filter(ownershipType == "Organisation",
         locationodscode %in% master_df$PRAC_CODE) %>%
  mutate(
    refined_ownership = case_when(
      !is.na(providercharitynumber) & providercharitynumber != "" ~ "Charity",
      is_community_interest_company == TRUE |
        is_community_interest_company == "True" ~ "CIC",
      company_type %in% c(
        "private-limited-guarant-nsc",
        "private-limited-guarant-nsc-limited-exemption",
        "registered-society-non-jurisdictional"
      ) ~ "Other non-profit",
      company_type %in% c("ltd", "llp") ~ "For-profit company",
      TRUE ~ NA_character_
    )
  )

check <- orgs %>%
  dplyr::filter(is.na(refined_ownership))


plot_org <- orgs %>%
  dplyr::select(refined_ownership, locationodscode )%>%
  dplyr::distinct(.keep_all = T)

unique_GPs <- master_df %>%
  dplyr::select(PRAC_CODE, PRAC_NAME)%>%
  dplyr::distinct(.keep_all=T)


plot_org <- plot_org %>%
  dplyr::left_join(.,  unique_GPs,   by = c("locationodscode" = "PRAC_CODE")
  )



library(dplyr)
library(ggplot2)
library(forcats)
library(scales)

# Harmonious palette aligned with your existing figures
PAL_OWNERSHIP <- c(
  `For-profit company` = "#1A6FBF",  # blue
  Charity              = "#D4622A",  # orange
  `Non-profit company`   = "#9B4A9E",  # purple
  Missing              = "grey70"
)

ownership_df <- plot_org %>%
  dplyr::mutate(refined_ownership = ifelse(refined_ownership=="Other non-profit", "Non-profit company",
                                           ifelse(refined_ownership=="CIC", "Non-profit company", refined_ownership)))%>%
  mutate(
    refined_ownership = fct_explicit_na(refined_ownership, na_level = "Missing")
  ) %>%
  dplyr::count(refined_ownership, name = "n") %>%
  mutate(
    refined_ownership = fct_reorder(refined_ownership, n)
  )     
fig_ownership <- ggplot(
  ownership_df,
  aes(x = refined_ownership, y = n, fill = refined_ownership)
) +
  geom_col(width = 0.68, colour = "grey25", linewidth = 0.25) +
  geom_text(
    aes(label = n),
    hjust = -0.10,
    size = 2.7,
    colour = "grey20"
  ) +
  coord_flip(clip = "off") +
  scale_fill_manual(values = PAL_OWNERSHIP, drop = FALSE) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.10)),
    labels = label_number()
  ) +
  labs(
    title = "Ownership type of Corporate-run GP Practices",
    x = NULL,
    y = "Count"
  ) +
  theme(
    legend.position = "none",
    plot.title = element_text(size = BASE_SIZE + 1, face = "bold"),
    axis.title = element_text(size = AXIS_SIZE),
    axis.text = element_text(size = AXIS_SIZE),
    panel.grid.major.y = element_blank()
  )+
  pub_theme



homes_company <- master_df %>% 
  dplyr::filter(year==2025,
                ownership_category=="Corporation")%>%
  dplyr::distinct(PRAC_CODE, .keep_all = T)%>%
  dplyr::group_by(providerid, providername)%>%
  dplyr::summarise(chain_size = n())%>%
  dplyr::ungroup()%>%
  dplyr::select(providername, chain_size)



fig_guo <- homes_company %>%
  dplyr::group_by(providername) %>%
  dplyr::summarise(
    n = sum(chain_size, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::slice_max(n, n = 15, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    providername = forcats::fct_reorder(providername, n)
  ) %>%
  ggplot(aes(x = providername, y = n)) +
  geom_segment(
    aes(xend = providername, y = 0, yend = n),
    colour = "grey60"
  ) +
  geom_point(
    size = 4,
    colour = viridis::viridis(1, begin = 0.3)
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    x = NULL,
    y = "Total practices owned (n, 2025)",
    title = "Largest corporate providers, by chain size"
  ) +
  theme_bw() 





fig1_E <- ggplot(chain_share_year, aes(x = year, y = pct_chain)) +
  geom_area(fill = COL_CHAIN, alpha = 0.18) +
  geom_line(linewidth = 1.1, colour = COL_CHAIN) +
  geom_point(size = 1.8, colour = COL_CHAIN) +
  geom_text(
    data = chain_labels,
    aes(label = lbl),
    vjust = if_else(chain_labels$year == min(chain_labels$year), -0.8, 1.2),
    fontface = "bold",
    size = 3.0,
    colour = COL_CHAIN
  ) +
  scale_x_continuous(breaks = c(2013, 2014,
                                2015, 2016,
                                2017, 2018,
                                2019, 2020,
                                2021, 2022,
                                2023, 2024,
                                2025, 2026)) +
  scale_y_continuous(
    limits = c(0, max(chain_share_year$pct_chain, na.rm = TRUE) * 1.15),
    labels = label_number(accuracy = 1, suffix = "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Share of practices run by a corporation",
    x = NULL,
    y = "% of practices"
  ) +
  pub_theme +
  theme(
    legend.position = "none",
    plot.margin = margin(5, 5, 0, 5),
    axis.title.x = element_blank()
  )




treatment_timing <- read.csv(curl("https://raw.githubusercontent.com/BenGoodair/gp_takeovers/refs/heads/main/Data/takeover_events_all_chain.csv"))%>%
  dplyr::rename(PRACTICE_CODE = pre_practice_code)%>%
  dplyr::mutate(g = factor(takeover_year))%>%
  dplyr::group_by(g)%>%
  dplyr::summarise(n_takeovers = n())%>%
  dplyr::ungroup()

fig1_f <- ggplot(treatment_timing, aes(x = g, y = n_takeovers)) +
  geom_col() +
  labs(
    title = "Number of corporate GP takeovers each year",
    x = "Year",
    y = "n of practices"
  ) +
  pub_theme +
  scale_x_discrete(breaks = c("2013", "2014",
                              "2015", "2016",
                              "2017", "2018",
                              "2019", "2020",
                              "2021", "2022",
                              "2023", "2024",
                              "2025", "2026")) +
  theme(
    legend.position = "none",
    plot.margin = margin(5, 5, 0, 5),
  )



# Harmonious palette aligned with your existing figures
PAL_contract <- c(
  `APMS` = "#1A6FBF",  # blue
  `GMS`              = "#D4622A",  # orange
  `PMS`                = "#6DAD60"
)

contract_df <- master_df %>%
  dplyr::filter(!is.na(Contract_Type),
                !is.na(ownership_category),
                Contract_Type!="UNKNOWN",
                Contract_Type!="Unknown")%>%
  dplyr::select(Contract_Type, ownership_category, )%>%
  dplyr::group_by(ownership_category)%>%
  mutate(
    Contract_Type = fct_explicit_na(Contract_Type, na_level = "Missing")
  ) %>%
  dplyr::count(Contract_Type, name = "n") %>%
  mutate(
    Contract_Type = fct_reorder(Contract_Type, n)
  )

fig_contract <- ggplot(
  contract_df,
  aes(x = Contract_Type, y = n, fill = Contract_Type)
) +
  geom_col(width = 0.68, colour = "grey25", linewidth = 0.25) +
  geom_text(
    aes(label = n),
    hjust = -0.10,
    size = 2.7,
    colour = "grey20"
  ) +
  coord_flip(clip = "off") +
  facet_wrap(~ownership_category)+
  scale_fill_manual(values = PAL_contract, drop = FALSE) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.10)),
    labels = label_number()
  ) +
  labs(
    title = "Contract type of GP Practices",
    subtitle = "Count of GP annual observations",
    x = NULL,
    y = "Count"
  ) +
  theme(
    legend.position = "none",
    plot.title = element_text(size = BASE_SIZE + 1, face = "bold"),
    axis.title = element_text(size = AXIS_SIZE),
    axis.text = element_text(size = AXIS_SIZE),
    panel.grid.major.y = element_blank()
  )+
  pub_theme


fig_contract


figure1 <- fig_guo/fig_ownership|fig1_E/fig1_f


# ggsave(plot=figure1, 
#        filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_1_rev.pdf",
#        width=13, height=8, dpi=600)
# ggsave(plot=figure1, 
#        filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_1.png",
#        width=13, height=8, dpi=600)


####Figure 2####

fig1_A <- ggplot(
  master_df%>%
    dplyr::select(ownership_category, TOTAL_GP_FTE_PER1K, NURSE_PER1K)%>%
    tidyr::pivot_longer(names_to = "metric", values_to = "value",cols = c("NURSE_PER1K", "TOTAL_GP_FTE_PER1K"))%>%
    dplyr::mutate(metric_label = ifelse(metric=="TOTAL_GP_FTE_PER1K", "Qualified GP FTE\nper 1,000 patients",
                                        ifelse(metric=="NURSE_PER1K", "Nursing FTE\nper 1,000 patients", NA)))%>%
    filter(!is.na(ownership_category), !is.na(value)) %>%
    group_by(metric) %>%
    mutate(p99 = quantile(value, 0.99, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(value <= p99) %>%
    select(-p99),
  aes(x = value, y = ownership_category, fill = ownership_category, colour = ownership_category)
) +
  ggdist::stat_halfeye(
    orientation = "y",
    adjust = 0.9,
    width = 0.55,
    .width = 0,
    justification = -0.22,
    point_colour = NA,
    alpha = 0.80
  )  +
  geom_point(
    position = position_jitter(height = 0.08, width = 0, seed = 1),
    size = 0.45,
    alpha = 0.35,
    stroke = 0
  ) +
  geom_boxplot(
    orientation = "y",
    width = 0.18,
    outlier.shape = NA,
    linewidth = 0.35,
    fill = NA,
    colour = "grey25"
  )+
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 2.8,
    fill = "black",
    colour = "black",    show.legend = FALSE
  ) +
  facet_wrap(~ metric_label, scales = "free_x", nrow = 1) +
  scale_fill_manual(values = PAL, drop = FALSE) +
  scale_colour_manual(values = PAL, drop = FALSE) +
  scale_x_continuous(labels = label_number(accuracy = 0.01)) +
  labs(
    title = "A. Workforce supply",
    x = "FTE per 1,000 registered patients",
    y = NULL
  ) +
  pub_theme+
  theme(legend.position = "none")

fig1_B <- ggplot(
  master_df%>%
    dplyr::select(ownership_category, year, TOTAL_GP_FTE_PER1K, NURSE_PER1K)%>%
    tidyr::pivot_longer(names_to = "metric", values_to = "value",cols = c("NURSE_PER1K", "TOTAL_GP_FTE_PER1K"))%>%
    dplyr::mutate(metric_label = ifelse(metric=="TOTAL_GP_FTE_PER1K", "Qualified GP FTE\nper 1,000 patients",
                                        ifelse(metric=="NURSE_PER1K", "Nursing FTE\nper 1,000 patients", NA)))%>%
    filter(!is.na(ownership_category), !is.na(value), year > 2012)%>%
    dplyr::group_by(year, metric_label, ownership_category)%>%
    dplyr::summarise(value=mean(value, na.rm=T))%>%
    dplyr::ungroup(),
  aes(x = year, y = value, colour = ownership_category, group = ownership_category)
) +
  geom_line(linewidth = 0.55) +
  geom_point(size = 1.0) +
  facet_wrap(~ metric_label, scales = "free_y", nrow = 1) +
  scale_colour_manual(values = PAL, drop = FALSE) +
  scale_y_continuous(labels = label_number(accuracy = 0.01)) +
  scale_x_continuous(breaks = pretty_breaks()) +
  labs(
    title = "",
    x = "Year",
    y = "FTE per 1,000 registered patients"
  ) +
  pub_theme+
  theme(legend.position = "none")

fig1_C <- ggplot(
  master_df%>%
    dplyr::select(ownership_category, appointment_good, overall_good)%>%
    tidyr::pivot_longer(names_to = "metric", values_to = "value",cols = c("appointment_good", "overall_good"))%>%
    dplyr::mutate(metric_label = ifelse(metric=="overall_good", "Overall practice experience\ngood",
                                        ifelse(metric=="appointment_good", "Appointment experience\ngood", NA)))%>%
    filter(!is.na(ownership_category), !is.na(value)),
  aes(x = value, y = ownership_category, fill = ownership_category, colour = ownership_category)
) +
  ggdist::stat_halfeye(
    orientation = "y",
    adjust = 1.2,
    width = 0.55,
    .width = 0,
    justification = -0.22,
    point_colour = NA,
    alpha = 0.80
  ) +
  geom_point(
    position = position_jitter(height = 0.08, width = 0, seed = 1),
    size = 0.45,
    alpha = 0.35,
    stroke = 0
  ) +
  geom_boxplot(
    orientation = "y",
    width = 0.18,
    outlier.shape = NA,
    linewidth = 0.35,
    fill = NA,
    colour = "grey25"
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 2.8,
    fill = "black",
    colour = "black",
    show.legend = FALSE
  )+
  facet_wrap(~ metric_label, scales = "free_x", nrow = 1) +
  scale_fill_manual(values = PAL, drop = FALSE) +
  scale_colour_manual(values = PAL, drop = FALSE) +
  scale_x_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  labs(
    title = "C  Patient experience",
    x = "Patients reporting good experience (%)",
    y = NULL
  ) +
  pub_theme+
  theme(legend.position = "none")

fig1_D <- ggplot(
  master_df%>%
    dplyr::select(ownership_category, year, overall_good, appointment_good)%>%
    tidyr::pivot_longer(names_to = "metric", values_to = "value",cols = c("overall_good", "appointment_good"))%>%
    dplyr::mutate(metric_label = ifelse(metric=="overall_good", "Overall practice experience\ngood",
                                        ifelse(metric=="appointment_good", "Appointment experience\ngood", NA)))%>%
    filter(!is.na(ownership_category), !is.na(value), year > 2012)%>%
    dplyr::group_by(year, metric_label, ownership_category)%>%
    dplyr::summarise(value=mean(value, na.rm=T))%>%
    dplyr::ungroup()%>% 
    filter(!is.na(ownership_category), !is.na(value), year > 2012),
  aes(x = year, y = value, colour = ownership_category, group = ownership_category)
) +
  geom_line(linewidth = 0.55) +
  geom_point(size = 1.0) +
  facet_wrap(~ metric_label, scales = "free_y", nrow = 1) +
  scale_colour_manual(values = PAL, drop = FALSE) +
  scale_y_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  scale_x_continuous(breaks = pretty_breaks()) +
  labs(
    title = "",
    x = "Year",
    y = "Patients reporting good experience (%)"
  ) +
  pub_theme+
  theme(legend.position = "none")



# qof <- read.csv(curl("https://raw.githubusercontent.com/BenGoodair/gp_takeovers/refs/heads/main/Data/qof_annual.csv"))%>%
#   dplyr::rename(PRACTICE_CODE = PRAC_CODE)%>%
#   left_join(ownership_annual, by = c("PRACTICE_CODE", "year"))
# 




fig1_Cqof <- ggplot(
  master_df %>%
    dplyr::select(QOF_percent, ownership_category, PRAC_CODE)%>%
    filter(!is.na(ownership_category), !is.na(QOF_percent))%>%
    dplyr::group_by(PRAC_CODE,ownership_category, QOF_percent)%>%
    dplyr::summarise(QOF_percent = mean(QOF_percent, na.rm=T))%>%
    dplyr::ungroup(),
  aes(x = QOF_percent, y = ownership_category, fill = ownership_category, colour = ownership_category)
) +
  ggdist::stat_halfeye(
    orientation = "y",
    adjust = 1.2,
    width = 0.55,
    .width = 0,
    justification = -0.22,
    point_colour = NA,
    alpha = 0.80
  ) +
  geom_point(
    position = position_jitter(height = 0.08, width = 0, seed = 1),
    size = 0.45,
    alpha = 0.35,
    stroke = 0
  ) +
  geom_boxplot(
    orientation = "y",
    width = 0.18,
    outlier.shape = NA,
    linewidth = 0.35,
    fill = NA,
    colour = "grey25"
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 2.8,
    fill = "black",
    colour = "black",
    show.legend = FALSE
  )+
  scale_fill_manual(values = PAL, drop = FALSE) +
  scale_colour_manual(values = PAL, drop = FALSE) +
  scale_x_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  labs(
    title = "B. Quality Outcomes Framework (QOF)",
    x = "Percentage of points achieved (%)",
    y = NULL
  ) +
  pub_theme+
  theme(legend.position = "none")





fig1_Dqof <- ggplot(
  master_df%>%
    dplyr::select(ownership_category, year, QOF_percent)%>%
    filter(!is.na(ownership_category), !is.na(QOF_percent), year > 2012)%>%
    dplyr::group_by(year, ownership_category)%>%
    dplyr::summarise(QOF_percent=mean(QOF_percent, na.rm=T))%>%
    dplyr::ungroup(),
  aes(x = year, y = QOF_percent, colour = ownership_category, group = ownership_category)
) +
  geom_line(linewidth = 0.55) +
  geom_point(size = 1.0) +
  scale_colour_manual(values = PAL, drop = FALSE) +
  scale_y_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  scale_x_continuous(breaks = pretty_breaks()) +
  labs(
    title = "",
    x = "Year",
    y = "Percentage of points achieved (%)"
  ) +
  pub_theme+
  theme(  legend.text = element_text(size = 11),
          legend.direction = "vertical"
  )









figure_1_panel <- (fig1_A | fig1_B) /  (fig1_Cqof | fig1_Dqof) / (fig1_C | fig1_D)  +
  plot_layout( guides = "collect")

figure_1_panel

# 
# ggsave(plot=figure_1_panel, 
#        filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_2.pdf",
#        width=11, height=8, dpi=600)
# ggsave(plot=figure_1_panel, 
#        filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_2.png",
#        width=11, height=8, dpi=600)
# 
# ggsave(plot=figure_1_panel, 
#        filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_2.svg",
#        width=11, height=8, dpi=600)

####Table 2: cross sectional regressions####



library(dplyr)
library(modelsummary)
library(sandwich)

df <- master_df %>%
  mutate(
    ownership_category = relevel(factor(ownership_category), ref = "Independent"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000,
    across(
      c(TOTAL_GP_FTE_PER1K, NURSE_PER1K, QOF_percent, overall_good, appointment_good, resprate),
      ~ as.numeric(scale(.)),
      .names = "z_{.col}"
    )
  )



library(ordinal)

mods <- list(
  "GP FTE per 1,000" = lm(z_TOTAL_GP_FTE_PER1K ~ ownership_category  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "Nurses per 1,000" = lm(z_NURSE_PER1K ~ ownership_category  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "QOF points" = lm(z_QOF_percent ~ ownership_category  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                    data = df),
  "Overall good" = lm(z_overall_good ~ ownership_category  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                      data = df),
  "Appointment good" = lm(z_appointment_good ~ ownership_category  + qof_prevalence_composite_2013 +Dispensing_Practice+ Practice_Rurality+ life_expectancy+ index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df)
)

library(modelsummary)
library(sandwich)
library(lmtest)
library(dplyr)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}



library(modelsummary)
library(dplyr)
library(tidyr)
library(purrr)
library(gt)

labs <- c(
  ownership_categoryCorporation = "Corporate provider (ref Independent)",
  Practice_RuralityUrban        = "Urban location (ref Rural)",
  Dispensing_PracticeYes        = "Dispensing practice (ref non-dispensing)",
  imd25                         = "Index of Multiple Deprivation (IMD)",
  TOTAL_PATIENTS                = "Registered patients (thousands)"
)

names(mods) <- c("GP FTE per 1,000", "Nurses FTE per 1,000", "QOF points",
                 "Overall satisfaction", "Appointment satisfaction")

fmt_p <- function(p) {
  ifelse(p < 0.0001, "<0.0001",
         formatC(signif(p, 2), format = "fg", digits = 2, flag = "#"))
}

# Coefficient rows
coefs <- imap_dfr(mods, ~ get_estimates(.x, vcov = vcov_cluster) %>%
                    filter(term %in% names(labs)) %>%
                    transmute(model = .y, term,
                              coef = sprintf("%.2f (%.2f, %.2f)", estimate, conf.low, conf.high),
                              p = fmt_p(p.value))) %>%
  pivot_wider(names_from = model, values_from = c(coef, p), names_glue = "{model}__{.value}")

# Fit-statistic rows
gof <- imap_dfr(mods, ~ tibble(model = .y,
                               Num.Obs. = as.character(nobs(.x)),
                               R2 = sprintf("%.4f", summary(.x)$r.squared))) %>%
  pivot_longer(-model, names_to = "term", values_to = "coef") %>%
  mutate(p = "") %>%
  pivot_wider(names_from = model, values_from = c(coef, p), names_glue = "{model}__{.value}")

tab <- bind_rows(coefs, gof) %>%
  mutate(term = recode(term, !!!labs)) %>%
  select(term, all_of(c(t(outer(names(mods), c("__coef", "__p"), paste0)))))

# Build gt table
tab %>%
  gt(rowname_col = "term") %>%
  tab_spanner_delim(delim = "__") %>%
  cols_label(ends_with("__coef") ~ "Coef (95% CI)", ends_with("__p") ~ "p-value") %>%
  cols_align("center", -1) %>%
  tab_style(cell_text(weight = "bold"), cells_column_spanners()) %>%
  #tab_style(cell_borders("top", "black", px(1.5)), cells_stub(rows = term == "Num.Obs.")) %>%
  #tab_style(cell_borders("top", "black", px(1.5)), cells_body(rows = term == "Num.Obs.")) %>%
  tab_source_note("Outcomes are standardized to mean 0 and standard deviation 1.") %>%
  tab_source_note("Standard errors are clustered at GP practice level.") %>%
  tab_source_note("Year and region (Local Authority) fixed effects are included but not shown.") %>%
  tab_source_note("All models control for population and patient health at the beginning of time series (2013) (average life expectancy and QOF composite illness).") %>%
  tab_source_note("All models are linear regression models with continuous outcomes and either dummy or continuous explanatory variables.")

####Table 3:event study#####

panel_did_all <- master_df %>%
  dplyr::filter(g == 0 | g > first_year) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    gp_fte_per1k     = as.numeric(scale(TOTAL_GP_FTE_PER1K)),
    nurse_per1k      = as.numeric(scale(NURSE_PER1K)),
    TOTAL_NURSES_FTE = as.numeric(scale(TOTAL_NURSES_FTE)),
    TOTAL_GP_FTE     = as.numeric(scale(TOTAL_GP_FTE)),
    TOTAL_PATIENTS   = as.numeric(scale(TOTAL_PATIENTS)),
    appointment_good = as.numeric(scale(appointment_good)),
    overall_good     = as.numeric(scale(overall_good)),
    qof_percent       = as.numeric(scale(QOF_percent)),
    nhs_funding      = as.numeric(scale(Total_NHS_Payments_to_General_Practice_Minus_Deductions))
  )


run_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  att <- att_gt(
    yname   = outcome,
    tname   = "year",
    idname  = "practice_id",
    gname   = "g",
    xformla = ~ 1,
    na.rm = TRUE,
    data    = d,
    panel   = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group = control_group,
    est_method = "reg"
  )
  
  dyn <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  list(
    att  = att,
    dyn  = dyn,
    grp  = grp,
    simp = simp,
    p_att = ggdid(att, title = paste0("Group-time ATT: ", outcome_label)),
    p_dyn = ggdid(dyn, title = paste0("Event study: ", outcome_label)),
    p_grp = ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  )
}

set.seed(123)

# If you have few never-treated practices, try control_group = "notyettreated"
res_gp       <- run_cs_did(panel_did_all, "gp_fte_per1k",     "GP FTE per 1,000 patients")
res_nu       <- run_cs_did(panel_did_all, "nurse_per1k",      "Nurse FTE per 1,000 patients")
res_nu_raw   <- run_cs_did(panel_did_all, "TOTAL_NURSES_FTE", "Nurse FTE total")
res_gp_raw   <- run_cs_did(panel_did_all, "TOTAL_GP_FTE",     "GP FTE total")
res_patients <- run_cs_did(panel_did_all, "TOTAL_PATIENTS",   "patient list")
res_app      <- run_cs_did(panel_did_all, "appointment_good", "Patient satisfaction with appointments")
res_ovr      <- run_cs_did(panel_did_all, "overall_good",     "Overall practice experience")
res_qof      <- run_cs_did(panel_did_all, "qof_percent",       "QOF points %")
res_spend    <- run_cs_did(panel_did_all, "nhs_funding",      "NHS funding")



extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.3f to %.3f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_gp,  "GP FTE per 1,000 patients"),
    extract_att(res_nu,  "Nurse FTE per 1,000 patients"),
    extract_att(res_qof, "QOF points %"),
    extract_att(res_app, "Patient satisfaction with appointments"),
    extract_att(res_ovr, "Patient satisfaction overall")
  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.0001, "<0.0001", sprintf("%.5f", `P value`))
  )

results_table %>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )



####Figure 3####
library(dplyr)
library(ggplot2)
library(patchwork)

# helper: extract ggdid dynamic objects
tidy_did_dyn <- function(dyn_obj, label){
  
  df <- data.frame(
    event_time = dyn_obj$egt,
    estimate   = dyn_obj$att.egt,
    se         = dyn_obj$se.egt
  ) %>%
    mutate(
      ci_low  = estimate - 1.96 * se,
      ci_high = estimate + 1.96 * se,
      outcome = label
    )
  
  df
}

cost_df   <- tidy_did_dyn(res_spend$dyn, "NHS funding (z-score)")
qual_df   <- tidy_did_dyn(res_ovr$dyn,   "Patient experience (z-score)")



theme_bmj <- function(){
  theme_classic(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.title = element_text(face = "bold"),
      panel.grid.major.y = element_line(color = "grey90"),
      panel.grid.minor = element_blank(),
      legend.position = "none"
    )
}


p_cost <- ggplot(cost_df, aes(x = event_time, y = estimate)) +
  
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#d73027", alpha = 0.15) +
  
  geom_line(linewidth = 1.1, colour = "#d73027") +
  
  geom_vline(xintercept = 0, linewidth = 0.8) +
  
  labs(
    title = "A) Revenue from NHS increases after takeover",
    x = "Years relative to takeover",
    y = "Effect (SD units)"
  ) +
  
  theme_bmj()


p_quality <- ggplot(qual_df, aes(x = event_time, y = estimate)) +
  
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#4575b4", alpha = 0.15) +
  
  geom_line(linewidth = 1.1, colour = "#4575b4") +
  
  geom_vline(xintercept = 0, linewidth = 0.8) +
  
  labs(
    title = "B) Patient experience declines after takeover",
    x = "Years relative to takeover",
    y = "Effect (SD units)"
  ) +
  
  theme_bmj()


final_figure <- p_cost / p_quality +
  plot_annotation(
    title = "Impact of corporate takeover on general practice",
    subtitle = "Event-study estimates (Callaway & Sant’Anna; 95% confidence intervals)",
    theme = theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 12)
    )
  )

final_figure


# ggsave(plot=final_figure, filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_3.png", width=9, height=9, dpi=600)
# ggsave(plot=final_figure, filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_3.svg", width=9, height=9, dpi=600)
# ggsave(plot=final_figure, filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/figure_3.pdf", width=9, height=9, dpi=600)


####APPENDIX#####
####dynamic figure####
# helper: extract ggdid dynamic objects
tidy_did_dyn <- function(dyn_obj, label){
  
  df <- data.frame(
    event_time = dyn_obj$egt,
    estimate   = dyn_obj$att.egt,
    se         = dyn_obj$se.egt
  ) %>%
    mutate(
      ci_low  = estimate - 1.96 * se,
      ci_high = estimate + 1.96 * se,
      outcome = label
    )
  
  df
}

gp   <- tidy_did_dyn(res_gp$dyn, "GP FTE (z-score)")
nurse   <- tidy_did_dyn(res_nu$dyn, "Nurse FTW (z-score)")
qof   <- tidy_did_dyn(res_qof$dyn, "QOF (z-score)")
overall   <- tidy_did_dyn(res_ovr$dyn,   "Overall patient experience (z-score)")
appoint   <- tidy_did_dyn(res_app$dyn,   "Appointment patient experience (z-score)")



theme_bmj <- function(){
  theme_classic(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.title = element_text(face = "bold"),
      panel.grid.major.y = element_line(color = "grey90"),
      panel.grid.minor = element_blank(),
      legend.position = "none"
    )
}


p_gp <- ggplot(gp, aes(x = event_time, y = estimate)) +
  
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#d73027", alpha = 0.15) +
  
  geom_line(linewidth = 1.1, colour = "#d73027") +
  
  geom_vline(xintercept = 0, linewidth = 0.8) +
  
  labs(
    title = "A) GP FTE",
    x = "Years relative to takeover",
    y = "Effect (SD units)"
  ) +
  
  theme_bmj()


p_nurse <- ggplot(nurse, aes(x = event_time, y = estimate)) +
  
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#d73027", alpha = 0.15) +
  
  geom_line(linewidth = 1.1, colour = "#d73027") +
  
  geom_vline(xintercept = 0, linewidth = 0.8) +
  
  labs(
    title = "B) Nurse FTE",
    x = "Years relative to takeover",
    y = "Effect (SD units)"
  ) +
  
  theme_bmj()

p_qof <- ggplot(qof, aes(x = event_time, y = estimate)) +
  
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#d73027", alpha = 0.15) +
  
  geom_line(linewidth = 1.1, colour = "#d73027") +
  
  geom_vline(xintercept = 0, linewidth = 0.8) +
  
  labs(
    title = "C) QOF",
    x = "Years relative to takeover",
    y = "Effect (SD units)"
  ) +
  
  theme_bmj()

p_overall <- ggplot(overall, aes(x = event_time, y = estimate)) +
  
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#d73027", alpha = 0.15) +
  
  geom_line(linewidth = 1.1, colour = "#d73027") +
  
  geom_vline(xintercept = 0, linewidth = 0.8) +
  
  labs(
    title = "D) Overall satisfaction",
    x = "Years relative to takeover",
    y = "Effect (SD units)"
  ) +
  
  theme_bmj()

p_app <- ggplot(appoint, aes(x = event_time, y = estimate)) +
  
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#d73027", alpha = 0.15) +
  
  geom_line(linewidth = 1.1, colour = "#d73027") +
  
  geom_vline(xintercept = 0, linewidth = 0.8) +
  
  labs(
    title = "E) Appointment satisfaction",
    x = "Years relative to takeover",
    y = "Effect (SD units)"
  ) +
  
  theme_bmj()


final_figure <- p_gp / p_nurse/p_qof /p_overall /p_app +
  plot_annotation(
    title = "Impact of corporate takeover on general practice",
    subtitle = "Event-study estimates (Callaway & Sant’Anna; 95% confidence intervals)",
    theme = theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 12)
    )
  )

final_figure







####spec curve####


library(dplyr)
library(purrr)
library(tidyr)
library(sandwich)
library(lmtest)
library(ggplot2)
# install.packages("patchwork") # if not already installed
library(patchwork)

candidate_controls <- c(
  "qof_prevalence_composite_2013",
  "life_expectancy",
  "index_of_multiple_deprivation_imd_score_weighted_avg",
  "Dispensing_Practice",
  "Practice_Rurality",
  "TOTAL_PATIENTS"
)

fe_blocks <- c("year", "locationlocalauthority")

toggle_vars <- c(candidate_controls, fe_blocks)

spec_grid <- expand.grid(
  setNames(rep(list(c(TRUE, FALSE)), length(toggle_vars)), toggle_vars)
) %>% as_tibble()

cat(sprintf("Specifications per outcome: %d\n", nrow(spec_grid)))
cat(sprintf("Outcomes: 5   |   Total models to fit: %d\n\n", nrow(spec_grid) * 5))


build_formula <- function(y, spec_row) {
  included <- toggle_vars[unlist(spec_row[toggle_vars]) == TRUE]
  rhs <- c("ownership_category", included)
  as.formula(paste(y, "~", paste(rhs, collapse = " + ")))
}

run_one_spec <- function(y, spec_row, spec_id, data) {
  
  f <- build_formula(y, spec_row)
  
  fit <- tryCatch(lm(f, data = data), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  
  co <- coef(fit)
  own_terms <- grep("^ownership_category", names(co), value = TRUE)
  if (length(own_terms) == 0) return(NULL)
  
  # Build the cluster vector explicitly (aligned to the rows lm() actually used,
  # since na.action drops incomplete rows) rather than using vcovCL's formula
  # interface, which relies on an environment lookup that breaks when the
  # formula is built inside a helper function like build_formula().
  used_rows <- as.numeric(rownames(model.frame(fit)))
  cluster_vec <- data$PRAC_CODE[used_rows]
  
  vc <- tryCatch(sandwich::vcovCL(fit, cluster = cluster_vec), error = function(e) NULL)
  if (is.null(vc)) return(NULL)
  se_all <- sqrt(diag(vc))
  
  map_dfr(own_terms, function(term_name) {
    est <- co[[term_name]]
    se  <- se_all[[term_name]]
    tibble(
      spec_id  = spec_id,
      term     = term_name,
      estimate = est,
      se       = se,
      ci_low   = est - 1.96 * se,
      ci_high  = est + 1.96 * se,
      p_value  = 2 * pnorm(-abs(est / se)),
      n_obs    = stats::nobs(fit)
    )
  }) %>%
    bind_cols(spec_row)
}

run_spec_curve <- function(data, y, y_label) {
  message(sprintf("Running specification curve for: %s ...", y_label))
  map_dfr(seq_len(nrow(spec_grid)), function(i) {
    run_one_spec(y, spec_grid[i, ], spec_id = i, data = data)
  }) %>%
    mutate(outcome = y_label)
}


outcomes <- list(
  list(y = "z_TOTAL_GP_FTE_PER1K", label = "GP FTE per 1,000"),
  list(y = "z_NURSE_PER1K",        label = "Nurses per 1,000"),
  list(y = "z_QOF_percent",         label = "QOF points"),
  list(y = "z_overall_good",       label = "Overall good"),
  list(y = "z_appointment_good",   label = "Appointment good")
)

set.seed(123)
spec_results <- map2_dfr(
  map_chr(outcomes, "y"),
  map_chr(outcomes, "label"),
  ~ run_spec_curve(df, .x, .y)
)

cat(sprintf("\nSuccessfully estimated %d / %d possible specification x outcome combinations\n",
            nrow(spec_results), nrow(spec_grid) * length(outcomes)))


spec_summary <- spec_results %>%
  group_by(outcome, term) %>%
  summarise(
    n_specs          = n(),
    median_estimate  = median(estimate, na.rm = TRUE),
    pct_positive     = round(mean(estimate > 0, na.rm = TRUE) * 100, 1),
    pct_sig_positive = round(mean(estimate > 0 & p_value < 0.05, na.rm = TRUE) * 100, 1),
    pct_sig_negative = round(mean(estimate < 0 & p_value < 0.05, na.rm = TRUE) * 100, 1),
    .groups = "drop"
  )

cat("\n=== Specification curve summary ===\n")
print(spec_summary)


control_labels <- c(
  qof_composite          = "QOF composite score",
  life_expectancy        = "Life expectancy",
  imd25                  = "IMD deprivation score",
  Dispensing_Practice    = "Dispensing practice",
  Practice_Rurality      = "Urban/rural",
  TOTAL_PATIENTS         = "List size (1,000s)",
  year                   = "Year fixed effects",
  locationlocalauthority = "Local authority fixed effects"
)

plot_spec_curve <- function(res, title_label) {
  
  res <- res %>%
    arrange(estimate) %>%
    mutate(
      spec_rank = row_number(),
      sig = p_value < 0.05
    )
  
  p_top <- ggplot(res, aes(x = spec_rank, y = estimate, ymin = ci_low, ymax = ci_high, colour = sig)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_pointrange(size = 0.15, fatten = 1) +
    scale_colour_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey40"),
                        labels = c(`TRUE` = "p < .05", `FALSE` = "n.s."),
                        name = NULL) +
    labs(y = "Effect of corporate ownership\n(vs Independent)", x = NULL, title = title_label) +
    theme_minimal(base_size = 11) +
    coord_cartesian(ylim=c(-0.8,0.8))+
    theme(legend.position = "top",
          axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          panel.grid.major.x = element_blank())
  
  control_df <- res %>%
    select(spec_rank, all_of(toggle_vars)) %>%
    pivot_longer(-spec_rank, names_to = "control", values_to = "included") %>%
    mutate(control = recode(control, !!!control_labels))
  
  p_bottom <- ggplot(control_df, aes(x = spec_rank, y = control)) +
    geom_tile(aes(alpha = included), fill = "steelblue4") +
    scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.08), guide = "none") +
    labs(x = "Specs ranked by effect size", y = NULL) +
    theme_minimal(base_size = 10) +
    theme(panel.grid = element_blank(),
          axis.text.x = element_blank(),
          axis.ticks.x = element_blank())
  
  p_top / p_bottom + plot_layout(heights = c(2, 1))
}

spec_plots <- list()

for (o in outcomes) {
  res_o <- spec_results %>% filter(outcome == o$label)
  
  for (trm in unique(res_o$term)) {
    res_ot <- res_o %>% filter(term == trm)
    plt <- plot_spec_curve(res_ot, paste0(o$label))
    spec_plots[[paste(o$label, trm)]] <- plt
    print(plt)
  }
}



fig <- wrap_plots(
  spec_plots$`GP FTE per 1,000 ownership_categoryCorporation`,
  spec_plots$`Nurses per 1,000 ownership_categoryCorporation`,
  spec_plots$`QOF points ownership_categoryCorporation`,
  spec_plots$`Overall good ownership_categoryCorporation`,
  spec_plots$`Appointment good ownership_categoryCorporation`,
  ncol = 5
)

ggsave(plot=fig, filename="~/Library/CloudStorage/OneDrive-Nexus365/GP_submission/revisions_lancet_pc/Figures/spec_curve.png", width=26, height=9, dpi=600)


####raw outcome values cross sectional####



df <- master_df %>%
  mutate(
    ownership_category = relevel(factor(ownership_category), ref = "Independent"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000,
    TOTAL_GP_FTE_PER1K = as.numeric(TOTAL_GP_FTE_PER1K),
    NURSE_PER1K = as.numeric(NURSE_PER1K),
    QOF_points = as.numeric(QOF_points),
    overall_good = as.numeric(overall_good),
    appointment_good = as.numeric(appointment_good)
  )



library(ordinal)
mods <- list(
  "GP FTE per 1,000" = lm(TOTAL_GP_FTE_PER1K ~ ownership_category  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "Nurses per 1,000" = lm(NURSE_PER1K ~ ownership_category  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "QOF points" = lm(QOF_points ~ ownership_category  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                    data = df),
  "Overall good" = lm(overall_good ~ ownership_category  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                      data = df),
  "Appointment good" = lm(appointment_good ~ ownership_category  + qof_prevalence_composite_2013 +Dispensing_Practice+ Practice_Rurality+ life_expectancy+ index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df)
)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}



library(modelsummary)
library(dplyr)
library(tidyr)
library(purrr)
library(gt)

labs <- c(
  ownership_categoryCorporation = "Corporate provider (ref Independent)",
  Practice_RuralityUrban        = "Urban location (ref Rural)",
  Dispensing_PracticeYes        = "Dispensing practice (ref non-dispensing)",
  index_of_multiple_deprivation_imd_score_weighted_avg                         = "Index of Multiple Deprivation (IMD)",
  TOTAL_PATIENTS                = "Registered patients (thousands)"
)

names(mods) <- c("GP FTE per 1,000", "Nurses FTE per 1,000", "QOF points",
                 "Overall satisfaction", "Appointment satisfaction")

fmt_p <- function(p) {
  ifelse(p < 0.0001, "<0.0001",
         formatC(signif(p, 2), format = "fg", digits = 2, flag = "#"))
}

# Coefficient rows
coefs <- imap_dfr(mods, ~ get_estimates(.x, vcov = vcov_cluster) %>%
                    filter(term %in% names(labs)) %>%
                    transmute(model = .y, term,
                              coef = sprintf("%.2f (%.2f, %.2f)", estimate, conf.low, conf.high),
                              p = fmt_p(p.value))) %>%
  pivot_wider(names_from = model, values_from = c(coef, p), names_glue = "{model}__{.value}")

# Fit-statistic rows
gof <- imap_dfr(mods, ~ tibble(model = .y,
                               Num.Obs. = as.character(nobs(.x)),
                               R2 = sprintf("%.4f", summary(.x)$r.squared))) %>%
  pivot_longer(-model, names_to = "term", values_to = "coef") %>%
  mutate(p = "") %>%
  pivot_wider(names_from = model, values_from = c(coef, p), names_glue = "{model}__{.value}")

tab <- bind_rows(coefs, gof) %>%
  mutate(term = recode(term, !!!labs)) %>%
  select(term, all_of(c(t(outer(names(mods), c("__coef", "__p"), paste0)))))

# Build gt table
tab %>%
  gt(rowname_col = "term") %>%
  tab_spanner_delim(delim = "__") %>%
  cols_label(ends_with("__coef") ~ "Coef (95% CI)", ends_with("__p") ~ "p-value") %>%
  cols_align("center", -1) %>%
  tab_style(cell_text(weight = "bold"), cells_column_spanners()) %>%
  #tab_style(cell_borders("top", "black", px(1.5)), cells_stub(rows = term == "Num.Obs.")) %>%
  #tab_style(cell_borders("top", "black", px(1.5)), cells_body(rows = term == "Num.Obs.")) %>%
  tab_source_note("Outcomes are standardized to mean 0 and standard deviation 1.") %>%
  tab_source_note("Standard errors are clustered at GP practice level.") %>%
  tab_source_note("Year and region (Local Authority) fixed effects are included but not shown.") %>%
  tab_source_note("All models control for population and patient health at the beginning of time series (2013) (average life expectancy and QOF composite illness).") %>%
  tab_source_note("All models are linear regression models with continuous outcomes and either dummy or continuous explanatory variables.")


####difference in response rate####

df <- master_df %>%
  mutate(
    ownership_category = relevel(factor(ownership_category), ref = "Independent"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000
  )

library(ordinal)
mods <- list(
  "Response rate (bivariate)" = lm(resprate ~ ownership_category  +  year+locationlocalauthority,
                                   data = df),
  "Response rate (with controls)" = lm(resprate ~ ownership_category  + qof_composite+life_expectancy + imd25 +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                                       data = df),
  "Response rate (with controls and satisfaction)" = lm(resprate ~ ownership_category *overall_good    + qof_composite+life_expectancy + imd25 +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                                                        data = df)
)

library(modelsummary)
library(sandwich)
library(lmtest)
library(dplyr)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}

# Custom coefficient table function (adds CI + p-values)
tidy_bmj <- function(model) {
  co <- coef(model)
  vc <- vcov_cluster(model)
  se <- sqrt(diag(vc))
  
  tibble(
    term = names(co),
    estimate = co,
    se = se,
    conf.low = co - 1.96 * se,
    conf.high = co + 1.96 * se,
    p.value = 2 * pnorm(-abs(co / se))
  )
}

# modelsummary with custom output
modelsummary(
  mods,
  vcov = vcov_cluster,
  
  coef_omit = "^year",
  
  coef_map = c(
    "ownership_categoryCorporation" = "Corporate provider (ref Independent)",
    "ownership_categoryCorporation:overall_good" = "Interaction: ownership*satisfaction",
    "Practice_RuralityUrban" = "Urban location (ref Rural)",
    "Dispensing_PracticeYes" = "Dispensing practice (ref No)",
    "imd25" = "IMD score",
    "TOTAL_PATIENTS" = "Registered patients (thousands)"
  ),
  
  # BMJ-style statistics: coefficient + CI + p-value
  estimate = "{estimate}",
  statistic = "({conf.low}, {conf.high}) | p={p.value}",
  
  fmt = 3,
  
  stars = FALSE,
  
  title = "Adjusted regressions with raw outcomes",
  
  notes = c(
    "Outcomes are standardised (mean = 0, SD = 1).",
    "Robust standard errors clustered at practice level.",
    "Year and local authority fixed effects included but omitted from table."
  ),
  
  output = "gt"
)




treatment_timing <- read.csv(curl("https://raw.githubusercontent.com/BenGoodair/gp_takeovers/refs/heads/main/Data/takeover_events_all_chain.csv"))%>%
  dplyr::rename(PRACTICE_CODE = pre_practice_code)%>%
  dplyr::mutate(g = takeover_year)




# One ownership value per practice-year
treat_timing <- patient_clean %>%
  select(PRACTICE_CODE, year) %>%
  distinct()  %>%
  arrange(PRACTICE_CODE, year) %>%
  group_by(PRACTICE_CODE) %>%
  summarise(
    first_year = min(year, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::left_join(treatment_timing )%>%
  dplyr::select(PRACTICE_CODE, first_year, g)%>%
  dplyr::mutate(g = ifelse(is.na(g), 0 , g))




patient_panel <- patient_clean %>%
  left_join(treat_timing, by = "PRACTICE_CODE") %>%
  select(PRACTICE_CODE, Practice_Name, year, ownership_category,
         resprate, overlap_days, g, first_year) %>%
  mutate(
    practice_id = as.integer(factor(PRACTICE_CODE)),
    resprate = scale(resprate)) %>%
  filter(g == 0 | g > first_year)

stopifnot(!any(duplicated(patient_panel[c("practice_id", "year")])))


set.seed(123)


# If you have few never-treated practices, change control_group to "notyettreated"
res_resp <- run_cs_did(patient_panel, "resprate", "response rate")


extract_att(res_resp,        "Response rate")





####GP FTE no trainees####

df <- master_df %>%
  mutate(
    ownership_category = relevel(factor(ownership_category), ref = "Independent"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000,
    TOTAL_GP_FTE__NOTRAIN_PER1K = scale(TOTAL_GP_FTE__NOTRAIN_PER1K)
  )

library(ordinal)
mods <- list(
  "GP FTE no trainees (bivariate)" = lm(TOTAL_GP_FTE__NOTRAIN_PER1K ~ ownership_category  +  year+locationlocalauthority,
                                        data = df),
  "GP FTE no trainees (with controls)" = lm(TOTAL_GP_FTE__NOTRAIN_PER1K ~ ownership_category  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                                            data = df)
)

library(modelsummary)
library(sandwich)
library(lmtest)
library(dplyr)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}

# Custom coefficient table function (adds CI + p-values)
tidy_bmj <- function(model) {
  co <- coef(model)
  vc <- vcov_cluster(model)
  se <- sqrt(diag(vc))
  
  tibble(
    term = names(co),
    estimate = co,
    se = se,
    conf.low = co - 1.96 * se,
    conf.high = co + 1.96 * se,
    p.value = 2 * pnorm(-abs(co / se))
  )
}

# modelsummary with custom output
modelsummary(
  mods,
  vcov = vcov_cluster,
  
  coef_omit = "^year",
  
  coef_map = c(
    "ownership_categoryCorporation" = "Corporate provider (ref Independent)",
    "Practice_RuralityUrban" = "Urban location (ref Rural)",
    "Dispensing_PracticeYes" = "Dispensing practice (ref No)",
    "imd25" = "IMD score",
    "TOTAL_PATIENTS" = "Registered patients (thousands)"
  ),
  
  # BMJ-style statistics: coefficient + CI + p-value
  estimate = "{estimate}",
  statistic = "({conf.low}, {conf.high}) | p={p.value}",
  
  fmt = 3,
  
  stars = FALSE,
  
  title = "Adjusted regressions with raw outcomes",
  
  notes = c(
    "Outcomes are standardised (mean = 0, SD = 1).",
    "Robust standard errors clustered at practice level.",
    "Year and local authority fixed effects included but omitted from table."
  ),
  
  output = "gt"
)




panel_did_all <- master_df %>%
  mutate(
    practice_id   = as.integer(factor(PRAC_CODE)),
    TOTAL_GP_FTE__NOTRAIN_PER1K  = scale(TOTAL_GP_FTE__NOTRAIN_PER1K)
  ) %>%
  # drop practices first observed after takeover or already treated at first obs
  filter( g == 0 | g > first_year)%>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = T)


stopifnot(!any(duplicated(panel_did_all[c("practice_id", "year")])))


set.seed(123)


# If you have few never-treated practices, change control_group to "notyettreated"
res_resp <- run_cs_did(panel_did_all, "TOTAL_GP_FTE__NOTRAIN_PER1K", "GP staff no trainees")


extract_att(res_resp,        "GP staff no trainees")





####raw outcome values takeover####

panel_did_all <- master_df %>%
  dplyr::filter(g == 0 | g > first_year) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    gp_fte_per1k  = as.numeric(TOTAL_GP_FTE_PER1K),
    nurse_per1k   = as.numeric(NURSE_PER1K),
    QOF_percent   = as.numeric(QOF_percent),
    appointment_good   = as.numeric(appointment_good),
    overall_good   = as.numeric(overall_good),
    TOTAL_PATIENTS   = as.numeric(TOTAL_PATIENTS),
    nhs_funding      = as.numeric(Total_NHS_Payments_to_General_Practice_Minus_Deductions)
  )


run_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  att <- att_gt(
    yname   = outcome,
    tname   = "year",
    idname  = "practice_id",
    gname   = "g",
    xformla = ~ 1,
    na.rm = TRUE,
    data    = d,
    panel   = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group = control_group,
    est_method = "reg"
  )
  
  dyn <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  list(
    att  = att,
    dyn  = dyn,
    grp  = grp,
    simp = simp,
    p_att = ggdid(att, title = paste0("Group-time ATT: ", outcome_label)),
    p_dyn = ggdid(dyn, title = paste0("Event study: ", outcome_label)),
    p_grp = ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  )
}

set.seed(123)

# If you have few never-treated practices, try control_group = "notyettreated"
res_gp <- run_cs_did(panel_did_all, "gp_fte_per1k",  "GP FTE per 1,000 patients")
res_nu <- run_cs_did(panel_did_all, "nurse_per1k",   "Nurse FTE per 1,000 patients")
res_qof <- run_cs_did(panel_did_all, "QOF_percent",   "QOF points %")
res_ovr <- run_cs_did(panel_did_all, "overall_good",   "Patient satisfaction overall")
res_app <- run_cs_did(panel_did_all, "appointment_good",   "Patient satisfaction with appointments")




extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.2f to %.2f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_gp,  "GP FTE per 1,000 patients"),
    extract_att(res_nu,  "Nurse FTE per 1,000 patients"),
    extract_att(res_qof, "QOF points %"),
    extract_att(res_app, "Patient satisfaction with appointments"),
    extract_att(res_ovr, "Patient satisfaction overall")
  ) %>%
  mutate(
    ATT = sprintf("%.2f", ATT),
    `P value` = ifelse(`P value` < 0.0001, "<0.0001", sprintf("%.4f", `P value`))
  )

results_table %>%
  dplyr::select(-SE)%>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )





####nhs spend models ####

panel_did_all <- master_df %>%
  dplyr::filter(g == 0 | g > first_year) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    nhs_funding_z      = as.numeric(scale(Total_NHS_Payments_to_General_Practice_Minus_Deductions)),
    nhs_funding_z      = as.numeric(Total_NHS_Payments_to_General_Practice_Minus_Deductions)
  )

# If you have few never-treated practices, try control_group = "notyettreated"
res_spend <- run_cs_did(panel_did_all, "nhs_funding",  "NHS funding")
res_spend_z <- run_cs_did(panel_did_all, "nhs_funding_z",  "NHS funding (standardised)")


results_table <-
  bind_rows(
    extract_att(res_spend,  "NHS Revenue"),
    extract_att(res_spend_z,  "NHS Revenue (standardised)")
  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.0001, "<0.0001", sprintf("%.5f", `P value`))
  )

results_table %>%
  dplyr::select(-SE)%>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )



####mechanims models####

res_nu_raw   <- run_cs_did(panel_did_all, "TOTAL_NURSES_FTE", "Nurse FTE total")
res_gp_raw   <- run_cs_did(panel_did_all, "TOTAL_GP_FTE",     "GP FTE total")
res_patients <- run_cs_did(panel_did_all, "TOTAL_PATIENTS",   "patient list")

extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.3f to %.3f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_gp_raw,  "GP FTE"),
    extract_att(res_nu_raw,  "Nurse FTE"),
    extract_att(res_patients, "Total patient list")
  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.0001, "<0.0001", sprintf("%.5f", `P value`))
  )

results_table %>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )


####Descriptive before/after plots####


library(dplyr)
library(ggplot2)


make_before_after_plots <- function(df, outcome, outcome_label, window = 5) {
  
  df2 <- df %>%
    mutate(
      treated = g > 0,
      event_time = ifelse(treated, year - g, NA_integer_),
      period = case_when(
        treated & year < g  ~ "Before takeover",
        treated & year >= g ~ "Post takeover",
        TRUE ~ NA_character_
      ),
      group = ifelse(treated, "Treated practices", "Never treated")
    )
  
  # 1) Calendar-time mean trends
  cal_sum <- df2 %>%
    group_by(year, group) %>%
    summarise(
      mean_y = mean(.data[[outcome]], na.rm = TRUE),
      .groups = "drop"
    )
  
  p_calendar <- ggplot(cal_sum, aes(x = year, y = mean_y, color = group)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    labs(
      title = paste0(outcome_label, ": mean outcome over calendar time"),
      x = "Year",
      y = paste0("Mean ", outcome_label),
      color = NULL
    ) +
    theme_minimal()
  
  # 2) Event-time mean trends around takeover
  ev_sum <- df2 %>%
    filter(treated, !is.na(event_time), event_time >= -window, event_time <= window) %>%
    group_by(event_time) %>%
    summarise(
      mean_y = mean(.data[[outcome]], na.rm = TRUE),
      .groups = "drop"
    )
  
  p_event <- ggplot(ev_sum, aes(x = event_time, y = mean_y)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    labs(
      title = paste0(outcome_label, ": mean outcome around takeover"),
      x = "Years relative to takeover",
      y = paste0("Mean ", outcome_label)
    ) +
    theme_minimal()
  
  # 3) Simple pre/post comparison for treated practices only
  pp_sum <- df2 %>%
    filter(treated, !is.na(period)) %>%
    group_by(period) %>%
    summarise(
      mean_y = mean(.data[[outcome]], na.rm = TRUE),
      se = sd(.data[[outcome]], na.rm = TRUE) / sqrt(n()),
      n = n(),
      .groups = "drop"
    )
  
  p_prepost <- ggplot(pp_sum, aes(x = period, y = mean_y)) +
    geom_col(width = 0.6) +
    geom_errorbar(aes(ymin = mean_y - 1.96 * se, ymax = mean_y + 1.96 * se),
                  width = 0.15) +
    labs(
      title = paste0(outcome_label, ": simple pre vs post average"),
      x = NULL,
      y = paste0("Mean ", outcome_label)
    ) +
    theme_minimal()
  
  list(
    calendar = p_calendar,
    event_time = p_event,
    pre_post = p_prepost,
    summary = pp_sum
  )
}


plots_app <- make_before_after_plots(
  panel_did_all,
  outcome = "appointment_good",
  outcome_label = "Patient satisfaction with appointments",
  window = 5
)

plots_qof <- make_before_after_plots(
  panel_did_all,
  outcome = "qof_percent",
  outcome_label = "QOF points",
  window = 5
)

plots_gps <- make_before_after_plots(
  panel_did_all,
  outcome = "gp_fte_per1k",
  outcome_label = "GPs FTE per patients",
  window = 5
)

plots_nurses <- make_before_after_plots(
  panel_did_all,
  outcome = "nurse_per1k",
  outcome_label = "Nurses FTE per patients",
  window = 5
)

plots_ovr <- make_before_after_plots(
  panel_did_all,
  outcome = "overall_good",
  outcome_label = "Overall practice experience",
  window = 5
)



# Print plots
prepost <-
  plots_gps$pre_post+
  plots_nurses$pre_post+
  plots_qof$pre_post+
  plots_app$pre_post+
  plots_ovr$pre_post


cal  <-
  plots_gps$calendar+
  plots_nurses$calendar+
  plots_qof$calendar+
  plots_app$calendar+
  plots_ovr$calendar



####Balance check: treated (t-1) vs never-treated, by cohort, then pooled####
library(dplyr)
library(ggplot2)

get_pretakeover_balance_bycohort <- function(df, outcome, outcome_label) {
  
  df2 <- df %>%
    mutate(
      treated = g > 0,
      event_time = ifelse(treated, year - g, NA_integer_)
    )
  
  # Treated obs at event_time == -2, keep their cohort (g) and year
  treated_pre <- df2 %>%
    filter(treated, event_time == -2) %>%
    mutate(cohort = g)
  
  # For each cohort's t-1 calendar year, get the never-treated mean in that same year
  cohort_years <- treated_pre %>% distinct(cohort, year)
  
  never_by_year <- df2 %>%
    filter(!treated) %>%
    group_by(year) %>%
    summarise(
      never_mean = mean(.data[[outcome]], na.rm = TRUE),
      never_n    = sum(!is.na(.data[[outcome]])),
      .groups = "drop"
    )
  
  treated_by_cohort <- treated_pre %>%
    group_by(cohort, year) %>%
    summarise(
      treated_mean = mean(.data[[outcome]], na.rm = TRUE),
      treated_n    = sum(!is.na(.data[[outcome]])),
      .groups = "drop"
    )
  
  cohort_compare <- treated_by_cohort %>%
    left_join(never_by_year, by = "year")
  
  # Pool across cohorts (weighted by treated cohort size) for one treated estimate,
  # and pool never-treated across the same set of years (weighted by n)
  treated_pooled <- treated_pre %>%
    summarise(
      mean_y = mean(.data[[outcome]], na.rm = TRUE),
      se     = sd(.data[[outcome]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[outcome]]))),
      n      = sum(!is.na(.data[[outcome]]))
    ) %>%
    mutate(group = "Treated (year before takeover)")
  
  never_pooled <- df2 %>%
    filter(!treated, year %in% cohort_years$year) %>%
    summarise(
      mean_y = mean(.data[[outcome]], na.rm = TRUE),
      se     = sd(.data[[outcome]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[outcome]]))),
      n      = sum(!is.na(.data[[outcome]]))
    ) %>%
    mutate(group = "Never treated (same years, cohort-matched)")
  
  bind_rows(treated_pooled, never_pooled) %>%
    mutate(
      ci_low  = mean_y - 1.96 * se,
      ci_high = mean_y + 1.96 * se,
      outcome = outcome_label
    )
}

# Run for each outcome
bal_gps    <- get_pretakeover_balance_bycohort(panel_did_all, "gp_fte_per1k",     "GPs FTE per patients")
bal_nurses <- get_pretakeover_balance_bycohort(panel_did_all, "nurse_per1k",      "Nurses FTE per patients")
bal_qof    <- get_pretakeover_balance_bycohort(panel_did_all,   "qof_percent",       "QOF points")
bal_app    <- get_pretakeover_balance_bycohort(panel_did_all,   "appointment_good", "Patient satisfaction (appts)")
bal_ovr    <- get_pretakeover_balance_bycohort(panel_did_all,   "overall_good",     "Overall practice experience")

balance_all <- bind_rows(bal_gps, bal_nurses, bal_qof, bal_app, bal_ovr) %>%
  mutate(outcome = factor(outcome, levels = c(
    "GPs FTE per patients", "Nurses FTE per patients", "QOF points",
    "Patient satisfaction (appts)", "Overall practice experience"
  )))

p_forest <- ggplot(balance_all, aes(x = mean_y, y = group, color = group)) +
  geom_pointrange(aes(xmin = ci_low, xmax = ci_high), size = 0.6, fatten = 3) +
  facet_wrap(~outcome, scales = "free_x", ncol = 1, strip.position = "top") +
  labs(
    title = "Pre-takeover levels: treated (year before takeover) vs never-treated",
    x = "Mean outcome (95% CI)",
    y = NULL,
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p_forest

####drop one takeover each ####

library(dplyr)
library(purrr)
library(did)
library(ggplot2)
library(tidyr)





loo_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  # practices that contribute a takeover event
  treated_practices <- df %>%
    filter(g != 0) %>%
    distinct(PRAC_CODE) %>%
    pull(PRAC_CODE)
  
  message(sprintf("[%s] %d takeover events to leave out, one at a time...",
                  outcome_label, length(treated_practices)))
  
  get_simple_att <- function(d) {
    dd <- d %>%
      select(practice_id, PRAC_CODE, year, g, all_of(outcome)) %>%
      filter(!is.na(.data[[outcome]]))
    
    att <- att_gt(
      yname   = outcome,
      tname   = "year",
      idname  = "practice_id",
      gname   = "g",
      xformla = ~ 1,
      data    = dd,
      panel   = TRUE,
      allow_unbalanced_panel = TRUE,
      control_group = control_group,
      est_method = "reg"
    )
    
    simp <- aggte(att, type = "simple", na.rm = TRUE)
    
    tibble(att = simp$overall.att, se = simp$overall.se)
  }
  
  # full-sample baseline, for reference line on the plot
  baseline <- get_simple_att(df) %>%
    mutate(dropped_practice = "Full sample (baseline)")
  
  # leave-one-out loop over each takeover event
  loo_results <- map_dfr(treated_practices, function(p) {
    d_loo <- df %>% filter(PRAC_CODE != p)
    
    out <- tryCatch(
      get_simple_att(d_loo),
      error = function(e) {
        message(sprintf("  -> dropping %s failed: %s", p, conditionMessage(e)))
        tibble(att = NA_real_, se = NA_real_)
      }
    )
    out %>% mutate(dropped_practice = as.character(p))
  })
  
  bind_rows(baseline, loo_results) %>%
    mutate(
      outcome     = outcome_label,
      ci_low      = att - 1.96 * se,
      ci_high     = att + 1.96 * se,
      p_value     = 2 * pnorm(-abs(att / se)),
      is_baseline = dropped_practice == "Full sample (baseline)"
    )
}



set.seed(123)

loo_gp  <- loo_cs_did(panel_did_all, "gp_fte_per1k",     "GP FTE per 1,000 patients")
loo_nu  <- loo_cs_did(panel_did_all, "nurse_per1k",      "Nurse FTE per 1,000 patients")
loo_qof <- loo_cs_did(panel_did_all,   "QOF_percent",       "QOF points (%)")
loo_app <- loo_cs_did(panel_did_all,   "appointment_good", "Patient satisfaction: appointments")
loo_ovr <- loo_cs_did(panel_did_all,   "overall_good",     "Patient satisfaction: overall")

loo_all <- bind_rows(loo_gp, loo_nu, loo_qof, loo_app, loo_ovr) %>%
  filter(!is.na(att))   # drop any failed iterations

# flag any leave-one-out estimate that flips sign or loses/gains significance
# relative to baseline, for a quick text summary alongside the figure
loo_flags <- loo_all %>%
  group_by(outcome) %>%
  mutate(
    baseline_att = att[is_baseline],
    baseline_sig = p_value[is_baseline] < 0.05,
    sign_flip    = !is_baseline & sign(att) != sign(baseline_att),
    sig_flip     = !is_baseline & (p_value < 0.05) != baseline_sig
  ) %>%
  ungroup()

cat("\n=== Practices whose removal flips the sign of the ATT ===\n")
print(loo_flags %>% filter(sign_flip) %>% select(outcome, dropped_practice, att, p_value))

cat("\n=== Practices whose removal flips statistical significance (5% level) ===\n")
print(loo_flags %>% filter(sig_flip) %>% select(outcome, dropped_practice, att, p_value))



plot_df <- loo_all %>%
  group_by(outcome) %>%
  mutate(
    baseline_att = att[is_baseline],
    label = ifelse(is_baseline, "Full sample", dropped_practice)
  ) %>%
  arrange(outcome, att) %>%
  mutate(label = factor(label, levels = unique(label))) %>%
  ungroup()

baseline_lines <- plot_df %>% distinct(outcome, baseline_att)

p_loo <- ggplot(plot_df, aes(x = label, y = att, ymin = ci_low, ymax = ci_high)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_hline(
    data = baseline_lines,
    aes(yintercept = baseline_att),
    linetype = "dotted", colour = "steelblue4", linewidth = 0.6,
    inherit.aes = FALSE
  ) +
  geom_pointrange(aes(colour = is_baseline, size = is_baseline)) +
  scale_colour_manual(values = c(`FALSE` = "grey20", `TRUE` = "firebrick"), guide = "none") +
  scale_size_manual(values = c(`FALSE` = 0.35, `TRUE` = 0.55), guide = "none") +
  coord_cartesian(ylim = c(-0.5, 0.5))+
  coord_flip() +
  facet_wrap(~ outcome, scales = "fixed", ncol = 5) +
  labs(
    title    = "Sensitivity of estimated takeover effects to individual events",
    x = NULL,
    y = "Average treatment effect on the treated (95% CI)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text      = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text.y      = element_text(size = 7)
  )

print(p_loo)


####missing data####
missingcheck <- master_df %>%
  dplyr::select(PRAC_CODE, year, TOTAL_PATIENTS, TOTAL_GP_FTE, TOTAL_NURSES_FTE, QOF_percent, appointment_good, overall_good, Total_NHS_Payments_to_General_Practice_Minus_Deductions)


library(tidyverse)
library(patchwork)
library(viridis)

vars <- c(
  "TOTAL_PATIENTS",
  "TOTAL_GP_FTE",
  "TOTAL_NURSES_FTE",
  "QOF_percent",
  "appointment_good",
  "overall_good",
  "Total_NHS_Payments_to_General_Practice_Minus_Deductions"
)

var_labels <- c(
  TOTAL_PATIENTS = "Patients",
  TOTAL_GP_FTE = "GP FTE",
  TOTAL_NURSES_FTE = "Nurse FTE",
  QOF_percent = "QOF",
  appointment_good = "Appointment experience",
  overall_good = "Overall experience",
  Total_NHS_Payments_to_General_Practice_Minus_Deductions = "NHS payments"
)


long_dat <- missingcheck %>%
  pivot_longer(
    all_of(vars),
    names_to = "variable",
    values_to = "value"
  ) %>%
  mutate(variable = recode(variable, !!!var_labels))


heat_dat <- long_dat %>%
  group_by(variable, year) %>%
  summarise(
    pct_missing = mean(is.na(value)) * 100,
    .groups = "drop"
  )

p_heat <- ggplot(
  heat_dat,
  aes(year,
      forcats::fct_rev(variable),
      fill = pct_missing)
) +
  geom_tile(colour = "white") +
  scale_fill_viridis(
    name = "% missing",
    option = "C",
    limits = c(0,100)
  ) +
  labs(
    x = NULL,
    y = NULL,
    title = "Missingness by year and variable"
  ) +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

line_dat <- heat_dat

p_line <- ggplot(
  line_dat,
  aes(year, pct_missing, colour = variable)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  labs(
    x = NULL,
    y = "% practices missing",
    colour = NULL,
    title = "Missingness over time"
  ) +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

practice_order <- missingcheck %>%
  mutate(
    row_missing =
      rowMeans(across(all_of(vars), ~is.na(.x)))
  ) %>%
  group_by(PRAC_CODE) %>%
  summarise(
    overall = mean(row_missing),
    .groups = "drop"
  ) %>%
  arrange(overall) %>%
  mutate(order = row_number())

raster_dat <- missingcheck %>%
  left_join(practice_order, by = "PRAC_CODE") %>%
  mutate(
    row_missing =
      rowMeans(across(all_of(vars), ~is.na(.x)))
  )

p_raster <- ggplot(
  raster_dat,
  aes(year, order, fill = row_missing)
) +
  geom_raster() +
  scale_fill_viridis(
    name = "Fraction\nmissing",
    option = "C",
    limits = c(0,1)
  ) +
  labs(
    x = NULL,
    y = "Practices",
    title = "Practice-year missingness"
  ) +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid = element_blank()
  )

hist_dat <- long_dat %>%
  group_by(PRAC_CODE, variable) %>%
  summarise(
    prop_missing = mean(is.na(value)),
    .groups = "drop"
  )

p_hist <- ggplot(
  hist_dat,
  aes(prop_missing)
) +
  geom_histogram(
    bins = 20,
    fill = "grey60",
    colour = "white"
  ) +
  facet_wrap(~variable, ncol = 2) +
  labs(
    x = "Proportion of years missing",
    y = "Practices",
    title = "Distribution of missingness across practices"
  ) +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.background = element_rect(fill = "grey95")
  )

(p_heat ) /
  (p_raster ) +
  plot_annotation(
    tag_levels = "A",
    title = "Patterns of missing data across practices, years and variables"
  ) &
  theme(
    plot.title = element_text(face = "bold")
  )


####check for reviewer####



fig1_Cqof <- ggplot(
  master_df %>%
    dplyr::select(QOF_points, ownership_category, PRAC_CODE, year)%>%
    filter(!is.na(ownership_category), !is.na(QOF_points), year>2012)%>%
    dplyr::group_by(PRAC_CODE,ownership_category, QOF_points, year)%>%
    dplyr::summarise(QOF_points = mean(QOF_points, na.rm=T))%>%
    dplyr::ungroup(),
  aes(x = QOF_points, y = ownership_category, fill = ownership_category, colour = ownership_category)
) +
  ggdist::stat_halfeye(
    orientation = "y",
    adjust = 1.2,
    width = 0.55,
    .width = 0,
    justification = -0.22,
    point_colour = NA,
    alpha = 0.80
  ) +
  geom_point(
    position = position_jitter(height = 0.08, width = 0, seed = 1),
    size = 0.45,
    alpha = 0.35,
    stroke = 0
  ) +
  geom_boxplot(
    orientation = "y",
    width = 0.18,
    outlier.shape = NA,
    linewidth = 0.35,
    fill = NA,
    colour = "grey25"
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 2.8,
    fill = "black",
    colour = "black",
    show.legend = FALSE
  )+
  scale_fill_manual(values = PAL, drop = FALSE) +
  scale_colour_manual(values = PAL, drop = FALSE) +
  scale_x_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  labs(
    title = "B. Quality Outcomes Framework (QOF)",
    x = "Percentage of points achieved (%)",
    y = NULL
  ) +
  pub_theme+
  theme(legend.position = "none")+
  facet_wrap(~year)


####contract only regs#####




library(dplyr)
library(modelsummary)
library(sandwich)

df <- master_df %>%
  mutate(
    Contract_Type = relevel(factor(Contract_Type), ref = "APMS"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000,
    across(
      c(TOTAL_GP_FTE_PER1K, NURSE_PER1K, QOF_percent, overall_good, appointment_good, resprate),
      ~ as.numeric(scale(.)),
      .names = "z_{.col}"
    )
  )



library(ordinal)

mods <- list(
  "GP FTE per 1,000" = lm(z_TOTAL_GP_FTE_PER1K ~ Contract_Type  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "Nurses per 1,000" = lm(z_NURSE_PER1K ~ Contract_Type  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "QOF points" = lm(z_QOF_percent ~ Contract_Type  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                    data = df),
  "Overall good" = lm(z_overall_good ~ Contract_Type  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                      data = df),
  "Appointment good" = lm(z_appointment_good ~ Contract_Type  + qof_prevalence_composite_2013 +Dispensing_Practice+ Practice_Rurality+ life_expectancy+ index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df)
)

library(modelsummary)
library(sandwich)
library(lmtest)
library(dplyr)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}

# Custom coefficient table function (adds CI + p-values)
tidy_bmj <- function(model) {
  co <- coef(model)
  vc <- vcov_cluster(model)
  se <- sqrt(diag(vc))
  
  tibble(
    term = names(co),
    estimate = co,
    se = se,
    conf.low = co - 1.96 * se,
    conf.high = co + 1.96 * se,
    p.value = 2 * pnorm(-abs(co / se))
  )
}

# modelsummary with custom output
modelsummary(
  mods,
  vcov = vcov_cluster,
  
  coef_omit = "^year",
  
  coef_map = c(
    "Contract_TypePMS" = "PMS contract (ref APMS)",
    "Contract_TypeGMS" = "GMS contract (ref APMS)",
    "Practice_RuralityUrban" = "Urban location (ref Rural)",
    "Dispensing_PracticeYes" = "Dispensing practice (ref No)",
    "imd25" = "IMD score",
    "TOTAL_PATIENTS" = "Registered patients (thousands)"
  ),
  
  # BMJ-style statistics: coefficient + CI + p-value
  estimate = "{estimate}",
  statistic = "({conf.low}, {conf.high}) | p={p.value}",
  
  fmt = 3,
  
  stars = FALSE,
  
  title = "Adjusted regressions with standardized outcomes",
  
  notes = c(
    "Outcomes are standardised (mean = 0, SD = 1).",
    "Robust standard errors clustered at practice level.",
    "Year and local authority fixed effects included but omitted from table."
  ),
  
  output = "gt"
)


#### owners ####


homes_company <- master_df %>% 
  dplyr::filter(year==2025)%>%
  dplyr::select(PRAC_CODE ,providername, TOTAL_PATIENTS, ownership_category)%>%
  dplyr::distinct(PRAC_CODE, .keep_all = T)%>%
  dplyr::select(providername, TOTAL_PATIENTS, ownership_category)




fig_guo <- homes_company %>%
  dplyr::filter(!is.na(ownership_category))%>%
  dplyr::group_by(providername, ownership_category) %>%
  dplyr::summarise(
    n = sum(TOTAL_PATIENTS, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::group_by(ownership_category) %>%
  dplyr::slice_max(n, n = 15, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    providername = forcats::fct_reorder(providername, n)
  ) %>%
  ggplot(aes(x = providername, y = n)) +
  geom_segment(
    aes(xend = providername, y = 0, yend = n),
    colour = "grey60"
  ) +
  geom_point(
    size = 4,
    colour = viridis::viridis(1, begin = 0.3)
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    x = NULL,
    y = "Total patients (2025, n)",
    title = "Largest independent and corporate providers, 2025"
  ) +
  theme_bw() +
  facet_wrap(~ownership_category, scales = "free")


####Payment mix####



library(dplyr)
library(modelsummary)
library(sandwich)

df <- master_df %>%
  mutate(
    ownership_category = relevel(factor(ownership_category), ref = "Independent"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000,
    premise_per = as.numeric(Total_premises_payments)/as.numeric(Total_NHS_Payments_to_General_Practice)*100,
    qof_per = as.numeric(Total_QOF_Payments)/as.numeric(Total_NHS_Payments_to_General_Practice)*100,
    enhanced_per = as.numeric(local_enhanced_services_payments)/as.numeric(Total_NHS_Payments_to_General_Practice)*100,
    drugs_per = as.numeric(Total_drugs_prescriptions)/as.numeric(Total_NHS_Payments_to_General_Practice)*100
    
  )



library(ordinal)

mods <- list(
  "QOF" = lm(qof_per ~ ownership_category  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
             data = df),
  "Enhanced services" = lm(enhanced_per ~ ownership_category  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                           data = df),
  "Drugs and Prescriptions" = lm(drugs_per ~ ownership_category  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                                 data = df),
  "Premises" = lm(premise_per ~ ownership_category  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                  data = df))

library(modelsummary)
library(sandwich)
library(lmtest)
library(dplyr)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}

# Custom coefficient table function (adds CI + p-values)
tidy_bmj <- function(model) {
  co <- coef(model)
  vc <- vcov_cluster(model)
  se <- sqrt(diag(vc))
  
  tibble(
    term = names(co),
    estimate = co,
    se = se,
    conf.low = co - 1.96 * se,
    conf.high = co + 1.96 * se,
    p.value = 2 * pnorm(-abs(co / se))
  )
}

# modelsummary with custom output
modelsummary(
  mods,
  vcov = vcov_cluster,
  
  coef_omit = "^year",
  
  coef_map = c(
    "ownership_categoryCorporation" = "Corporate provider (ref Independent)",
    "Practice_RuralityUrban" = "Urban location (ref Rural)",
    "Dispensing_PracticeYes" = "Dispensing practice (ref No)",
    "imd25" = "IMD score",
    "TOTAL_PATIENTS" = "Registered patients (thousands)"
  ),
  
  # BMJ-style statistics: coefficient + CI + p-value
  estimate = "{estimate}",
  statistic = "({conf.low}, {conf.high}) | p={p.value}",
  
  fmt = 3,
  
  stars = FALSE,
  
  title = "Adjusted regressions with standardized outcomes",
  
  notes = c(
    "Outcomes are standardised (mean = 0, SD = 1).",
    "Robust standard errors clustered at practice level.",
    "Year and local authority fixed effects included but omitted from table."
  ),
  
  output = "gt"
)










panel_did_all <- master_df %>%
  dplyr::filter(g == 0 | g > first_year) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    premise_per = as.numeric(Total_premises_payments)/as.numeric(Total_NHS_Payments_to_General_Practice)*100,
    qof_per = as.numeric(Total_QOF_Payments)/as.numeric(Total_NHS_Payments_to_General_Practice)*100,
    enhanced_per = as.numeric(local_enhanced_services_payments)/as.numeric(Total_NHS_Payments_to_General_Practice)*100,
    drugs_per = as.numeric(Total_drugs_prescriptions)/as.numeric(Total_NHS_Payments_to_General_Practice)*100
  )


run_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  att <- att_gt(
    yname   = outcome,
    tname   = "year",
    idname  = "practice_id",
    gname   = "g",
    xformla = ~ 1,
    na.rm = TRUE,
    data    = d,
    panel   = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group = control_group,
    est_method = "reg"
  )
  
  dyn <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  list(
    att  = att,
    dyn  = dyn,
    grp  = grp,
    simp = simp,
    p_att = ggdid(att, title = paste0("Group-time ATT: ", outcome_label)),
    p_dyn = ggdid(dyn, title = paste0("Event study: ", outcome_label)),
    p_grp = ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  )
}

set.seed(123)

# If you have few never-treated practices, try control_group = "notyettreated"
res_prem       <- run_cs_did(panel_did_all, "premise_per",     "Premises")
res_drug       <- run_cs_did(panel_did_all, "drugs_per",      "Dugs and Prescriptions")
res_qof   <- run_cs_did(panel_did_all, "qof_per", "QOF")
res_enhanced <- run_cs_did(panel_did_all, "enhanced_per",     "Enhanced services")



extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.3f to %.3f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_qof,  "QOF"),
    extract_att(res_enhanced,  "Enhanced services"),
    extract_att(res_drug, "Drugs and Prescriptions"),
    extract_att(res_prem, "Premises")  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.001, "<0.001", sprintf("%.3f", `P value`))
  )

results_table %>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )


####varying window length####
library(dplyr)
library(purrr)
library(tidyr)
library(ggplot2)
library(did)

# Assumes `panel_did_all` already exists (built as in your existing code).

outcomes <- c(
  gp_fte_per1k     = "GP FTE per 1,000 patients",
  nurse_per1k      = "Nurse FTE per 1,000 patients",
  qof_percent      = "QOF points %",
  appointment_good = "Patient satisfaction with appointments",
  overall_good     = "Patient satisfaction overall"
)

windows <- 1:10

# Simple ATT (same estimand as your table) using only treated observations
# within k years before/after takeover. Never-treated practices keep all years.
att_for_window <- function(df, outcome, k, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]])) %>%
    filter(g == 0 | is.infinite(g) | abs(year - g) <= k)
  
  out <- tryCatch({
    att <- att_gt(
      yname = outcome, tname = "year", idname = "practice_id", gname = "g",
      xformla = ~ 1, data = d, panel = TRUE, allow_unbalanced_panel = TRUE,
      control_group = control_group, est_method = "reg", na.rm = TRUE
    )
    simp <- aggte(att, type = "simple", na.rm = TRUE)
    tibble(
      estimate = simp$overall.att,
      se       = simp$overall.se,
      n_practices = n_distinct(d$practice_id),
      n_obs       = nrow(d)
    )
  }, error = function(e) {
    message("Failed: ", outcome, ", k = ", k, ": ", conditionMessage(e))
    tibble(estimate = NA_real_, se = NA_real_,
           n_practices = NA_integer_, n_obs = NA_integer_)
  })
  
  out %>% mutate(outcome = outcome, window = k)
}

set.seed(123)

results_window <- expand_grid(outcome = names(outcomes), k = windows) %>%
  mutate(res = map2(outcome, k, ~ att_for_window(panel_did_all, .x, .y))) %>%
  select(res) %>%
  unnest(res) %>%
  mutate(
    lower = estimate - 1.96 * se,
    upper = estimate + 1.96 * se,
    outcome_label = factor(outcomes[outcome], levels = outcomes)
  )

print(results_window %>% select(outcome_label, window, estimate, se, lower, upper, n_practices, n_obs),
      n = Inf)

p <- ggplot(results_window, aes(x = window, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_pointrange(aes(ymin = lower, ymax = upper), size = 0.4) +
  geom_line(colour = "grey60", linewidth = 0.3) +
  facet_wrap(~ outcome_label, ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = windows) +
  labs(
    x = "Years before and after takeover included in the analysis",
    y = "ATT (standardised units) with 95% CI",
    title = "Sensitivity of the ATT to the length of the event window"
  ) +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank())

print(p)
ggsave("/mnt/user-data/outputs/att_window_sensitivity.png", p, width = 10, height = 9, dpi = 300)

####only for-profits####



library(dplyr)
library(modelsummary)
library(sandwich)

df <- master_df %>%
  mutate(
    refined_ownership = relevel(factor(refined_ownership), ref = "Independent"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000,
    across(
      c(TOTAL_GP_FTE_PER1K, NURSE_PER1K, QOF_percent, overall_good, appointment_good, resprate),
      ~ as.numeric(scale(.)),
      .names = "z_{.col}"
    )
  )



library(ordinal)

mods <- list(
  "GP FTE per 1,000" = lm(z_TOTAL_GP_FTE_PER1K ~ refined_ownership  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "Nurses per 1,000" = lm(z_NURSE_PER1K ~ refined_ownership  + qof_prevalence_composite_2013+life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg +Dispensing_Practice+ Practice_Rurality+ TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df),
  "QOF points" = lm(z_QOF_percent ~ refined_ownership  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                    data = df),
  "Overall good" = lm(z_overall_good ~ refined_ownership  + qof_prevalence_composite_2013+Dispensing_Practice+ Practice_Rurality+ life_expectancy + index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                      data = df),
  "Appointment good" = lm(z_appointment_good ~ refined_ownership  + qof_prevalence_composite_2013 +Dispensing_Practice+ Practice_Rurality+ life_expectancy+ index_of_multiple_deprivation_imd_score_weighted_avg + TOTAL_PATIENTS + year+locationlocalauthority,
                          data = df)
)

library(modelsummary)
library(sandwich)
library(lmtest)
library(dplyr)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}

# Custom coefficient table function (adds CI + p-values)
tidy_bmj <- function(model) {
  co <- coef(model)
  vc <- vcov_cluster(model)
  se <- sqrt(diag(vc))
  
  tibble(
    term = names(co),
    estimate = co,
    se = se,
    conf.low = co - 1.96 * se,
    conf.high = co + 1.96 * se,
    p.value = 2 * pnorm(-abs(co / se))
  )
}

# modelsummary with custom output
modelsummary(
  mods,
  vcov = vcov_cluster,
  
  coef_omit = "^year",
  
  coef_map = c(
    "refined_ownershipFor-profit company" = "For-profit corporation (ref Independent)",
    "refined_ownershipCIC" = "Community Interest Corporation (ref Independent)",
    "refined_ownershipOther non-profit" = "Non-profit corporation (ref Independent)",
    "refined_ownershipCharity" = "Charitable corporation (ref Independent)",
    "Practice_RuralityUrban" = "Urban location (ref Rural)",
    "Dispensing_PracticeYes" = "Dispensing practice (ref No)",
    "imd25" = "IMD score",
    "TOTAL_PATIENTS" = "Registered patients (thousands)"
  ),
  
  # BMJ-style statistics: coefficient + CI + p-value
  estimate = "{estimate}",
  statistic = "({conf.low}, {conf.high}) | p={p.value}",
  
  fmt = 3,
  
  stars = FALSE,
  
  title = "Adjusted regressions with standardized outcomes",
  
  notes = c(
    "Outcomes are standardised (mean = 0, SD = 1).",
    "Robust standard errors clustered at practice level.",
    "Year and local authority fixed effects included but omitted from table."
  ),
  
  output = "gt"
)


panel_did_all <- master_df %>%
  dplyr::filter(for_profit_g == 0 | for_profit_g > first_year) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    gp_fte_per1k     = as.numeric(scale(TOTAL_GP_FTE_PER1K)),
    nurse_per1k      = as.numeric(scale(NURSE_PER1K)),
    TOTAL_NURSES_FTE = as.numeric(scale(TOTAL_NURSES_FTE)),
    TOTAL_GP_FTE     = as.numeric(scale(TOTAL_GP_FTE)),
    TOTAL_PATIENTS   = as.numeric(scale(TOTAL_PATIENTS)),
    appointment_good = as.numeric(scale(appointment_good)),
    overall_good     = as.numeric(scale(overall_good)),
    qof_percent       = as.numeric(scale(QOF_percent)),
    nhs_funding      = as.numeric(scale(Total_NHS_Payments_to_General_Practice_Minus_Deductions))
  )


run_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, for_profit_g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  att <- att_gt(
    yname   = outcome,
    tname   = "year",
    idname  = "practice_id",
    gname   = "for_profit_g",
    xformla = ~ 1,
    na.rm = TRUE,
    data    = d,
    panel   = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group = control_group,
    est_method = "reg"
  )
  
  dyn <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  list(
    att  = att,
    dyn  = dyn,
    grp  = grp,
    simp = simp,
    p_att = ggdid(att, title = paste0("Group-time ATT: ", outcome_label)),
    p_dyn = ggdid(dyn, title = paste0("Event study: ", outcome_label)),
    p_grp = ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  )
}

set.seed(123)

# If you have few never-treated practices, try control_group = "notyettreated"
res_gp       <- run_cs_did(panel_did_all, "gp_fte_per1k",     "GP FTE per 1,000 patients")
res_nu       <- run_cs_did(panel_did_all, "nurse_per1k",      "Nurse FTE per 1,000 patients")
res_nu_raw   <- run_cs_did(panel_did_all, "TOTAL_NURSES_FTE", "Nurse FTE total")
res_gp_raw   <- run_cs_did(panel_did_all, "TOTAL_GP_FTE",     "GP FTE total")
res_patients <- run_cs_did(panel_did_all, "TOTAL_PATIENTS",   "patient list")
res_app      <- run_cs_did(panel_did_all, "appointment_good", "Patient satisfaction with appointments")
res_ovr      <- run_cs_did(panel_did_all, "overall_good",     "Overall practice experience")
res_qof      <- run_cs_did(panel_did_all, "qof_percent",       "QOF points %")
res_spend    <- run_cs_did(panel_did_all, "nhs_funding",      "NHS funding")



extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.3f to %.3f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$for_profit_g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_gp,  "GP FTE per 1,000 patients"),
    extract_att(res_nu,  "Nurse FTE per 1,000 patients"),
    extract_att(res_qof, "QOF points %"),
    extract_att(res_app, "Patient satisfaction with appointments"),
    extract_att(res_ovr, "Patient satisfaction overall")
  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.001, "<0.001", sprintf("%.3f", `P value`))
  )

results_table %>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )



####only independent takeovers####




panel_did_all <- master_df %>%
  dplyr::filter(independent_g == 0 | independent_g > first_year) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    gp_fte_per1k     = as.numeric(scale(TOTAL_GP_FTE_PER1K)),
    nurse_per1k      = as.numeric(scale(NURSE_PER1K)),
    TOTAL_NURSES_FTE = as.numeric(scale(TOTAL_NURSES_FTE)),
    TOTAL_GP_FTE     = as.numeric(scale(TOTAL_GP_FTE)),
    TOTAL_PATIENTS   = as.numeric(scale(TOTAL_PATIENTS)),
    appointment_good = as.numeric(scale(appointment_good)),
    overall_good     = as.numeric(scale(overall_good)),
    qof_percent       = as.numeric(scale(QOF_percent)),
    nhs_funding      = as.numeric(scale(Total_NHS_Payments_to_General_Practice_Minus_Deductions))
  )


run_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, independent_g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  att <- att_gt(
    yname   = outcome,
    tname   = "year",
    idname  = "practice_id",
    gname   = "independent_g",
    xformla = ~ 1,
    na.rm = TRUE,
    data    = d,
    panel   = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group = control_group,
    est_method = "reg"
  )
  
  dyn <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  list(
    att  = att,
    dyn  = dyn,
    grp  = grp,
    simp = simp,
    p_att = ggdid(att, title = paste0("Group-time ATT: ", outcome_label)),
    p_dyn = ggdid(dyn, title = paste0("Event study: ", outcome_label)),
    p_grp = ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  )
}

set.seed(123)

# If you have few never-treated practices, try control_group = "notyettreated"
res_gp       <- run_cs_did(panel_did_all, "gp_fte_per1k",     "GP FTE per 1,000 patients")
res_nu       <- run_cs_did(panel_did_all, "nurse_per1k",      "Nurse FTE per 1,000 patients")
res_nu_raw   <- run_cs_did(panel_did_all, "TOTAL_NURSES_FTE", "Nurse FTE total")
res_gp_raw   <- run_cs_did(panel_did_all, "TOTAL_GP_FTE",     "GP FTE total")
res_patients <- run_cs_did(panel_did_all, "TOTAL_PATIENTS",   "patient list")
res_app      <- run_cs_did(panel_did_all, "appointment_good", "Patient satisfaction with appointments")
res_ovr      <- run_cs_did(panel_did_all, "overall_good",     "Overall practice experience")
res_qof      <- run_cs_did(panel_did_all, "qof_percent",       "QOF points %")
res_spend    <- run_cs_did(panel_did_all, "nhs_funding",      "NHS funding")



extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.3f to %.3f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$independent_g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_gp,  "GP FTE per 1,000 patients"),
    extract_att(res_nu,  "Nurse FTE per 1,000 patients"),
    extract_att(res_qof, "QOF points %"),
    extract_att(res_app, "Patient satisfaction with appointments"),
    extract_att(res_ovr, "Patient satisfaction overall")
  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.001, "<0.001", sprintf("%.3f", `P value`))
  )

results_table %>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )


####only single independent owners####
panel_did_all <- master_df %>%
  dplyr::filter(for_profit_g == 0 | for_profit_g > first_year) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    gp_fte_per1k     = as.numeric(scale(TOTAL_GP_FTE_PER1K)),
    nurse_per1k      = as.numeric(scale(NURSE_PER1K)),
    TOTAL_NURSES_FTE = as.numeric(scale(TOTAL_NURSES_FTE)),
    TOTAL_GP_FTE     = as.numeric(scale(TOTAL_GP_FTE)),
    TOTAL_PATIENTS   = as.numeric(scale(TOTAL_PATIENTS)),
    appointment_good = as.numeric(scale(appointment_good)),
    overall_good     = as.numeric(scale(overall_good)),
    qof_percent       = as.numeric(scale(QOF_percent)),
    nhs_funding      = as.numeric(scale(Total_NHS_Payments_to_General_Practice_Minus_Deductions))
  )


run_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, for_profit_g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  att <- att_gt(
    yname   = outcome,
    tname   = "year",
    idname  = "practice_id",
    gname   = "for_profit_g",
    xformla = ~ 1,
    na.rm = TRUE,
    data    = d,
    panel   = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group = control_group,
    est_method = "reg"
  )
  
  dyn <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  list(
    att  = att,
    dyn  = dyn,
    grp  = grp,
    simp = simp,
    p_att = ggdid(att, title = paste0("Group-time ATT: ", outcome_label)),
    p_dyn = ggdid(dyn, title = paste0("Event study: ", outcome_label)),
    p_grp = ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  )
}

set.seed(123)

# If you have few never-treated practices, try control_group = "notyettreated"
res_gp       <- run_cs_did(panel_did_all, "gp_fte_per1k",     "GP FTE per 1,000 patients")
res_nu       <- run_cs_did(panel_did_all, "nurse_per1k",      "Nurse FTE per 1,000 patients")
res_nu_raw   <- run_cs_did(panel_did_all, "TOTAL_NURSES_FTE", "Nurse FTE total")
res_gp_raw   <- run_cs_did(panel_did_all, "TOTAL_GP_FTE",     "GP FTE total")
res_patients <- run_cs_did(panel_did_all, "TOTAL_PATIENTS",   "patient list")
res_app      <- run_cs_did(panel_did_all, "appointment_good", "Patient satisfaction with appointments")
res_ovr      <- run_cs_did(panel_did_all, "overall_good",     "Overall practice experience")
res_qof      <- run_cs_did(panel_did_all, "qof_percent",       "QOF points %")
res_spend    <- run_cs_did(panel_did_all, "nhs_funding",      "NHS funding")



extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.3f to %.3f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$for_profit_g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_gp,  "GP FTE per 1,000 patients"),
    extract_att(res_nu,  "Nurse FTE per 1,000 patients"),
    extract_att(res_qof, "QOF points %"),
    extract_att(res_app, "Patient satisfaction with appointments"),
    extract_att(res_ovr, "Patient satisfaction overall")
  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.001, "<0.001", sprintf("%.3f", `P value`))
  )

results_table %>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )



####Comparing takeovers to singular independent providers####

# Identify practices that have ALWAYS had one independent provider

independent_only_practices <- master_df %>%
  dplyr::filter(!is.na(ownership_category))%>%
  group_by(PRAC_CODE) %>%
  summarise(
    n_providers = n_distinct(providerid, na.rm = TRUE),
    
    all_independent = all(
      ownership_category == "Independent"
    ),
    
    .groups = "drop"
  ) %>%
  filter(
    n_providers == 1,
    all_independent == TRUE
  ) %>%
  pull(PRAC_CODE)

panel_did_all <- master_df %>%
  dplyr::filter(
    (g > first_year) |
      (g == 0 & PRAC_CODE %in% independent_only_practices)
  ) %>%
  # TEMPORARY: one row per practice-year until duplicates are resolved
  dplyr::arrange(PRAC_CODE, year, dplyr::desc(TOTAL_PATIENTS)) %>%
  dplyr::distinct(PRAC_CODE, year, .keep_all = TRUE) %>%
  dplyr::mutate(
    practice_id      = as.integer(factor(PRAC_CODE)),
    gp_fte_per1k     = as.numeric(scale(TOTAL_GP_FTE_PER1K)),
    nurse_per1k      = as.numeric(scale(NURSE_PER1K)),
    TOTAL_NURSES_FTE = as.numeric(scale(TOTAL_NURSES_FTE)),
    TOTAL_GP_FTE     = as.numeric(scale(TOTAL_GP_FTE)),
    TOTAL_PATIENTS   = as.numeric(scale(TOTAL_PATIENTS)),
    appointment_good = as.numeric(scale(appointment_good)),
    overall_good     = as.numeric(scale(overall_good)),
    qof_percent       = as.numeric(scale(QOF_percent)),
    nhs_funding      = as.numeric(scale(Total_NHS_Payments_to_General_Practice_Minus_Deductions))
  )


run_cs_did <- function(df, outcome, outcome_label, control_group = "nevertreated") {
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  att <- att_gt(
    yname   = outcome,
    tname   = "year",
    idname  = "practice_id",
    gname   = "g",
    xformla = ~ 1,
    na.rm = TRUE,
    data    = d,
    panel   = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group = control_group,
    est_method = "reg"
  )
  
  dyn <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  list(
    att  = att,
    dyn  = dyn,
    grp  = grp,
    simp = simp,
    p_att = ggdid(att, title = paste0("Group-time ATT: ", outcome_label)),
    p_dyn = ggdid(dyn, title = paste0("Event study: ", outcome_label)),
    p_grp = ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  )
}

set.seed(123)

# If you have few never-treated practices, try control_group = "notyettreated"
res_gp       <- run_cs_did(panel_did_all, "gp_fte_per1k",     "GP FTE per 1,000 patients")
res_nu       <- run_cs_did(panel_did_all, "nurse_per1k",      "Nurse FTE per 1,000 patients")
res_nu_raw   <- run_cs_did(panel_did_all, "TOTAL_NURSES_FTE", "Nurse FTE total")
res_gp_raw   <- run_cs_did(panel_did_all, "TOTAL_GP_FTE",     "GP FTE total")
res_patients <- run_cs_did(panel_did_all, "TOTAL_PATIENTS",   "patient list")
res_app      <- run_cs_did(panel_did_all, "appointment_good", "Patient satisfaction with appointments")
res_ovr      <- run_cs_did(panel_did_all, "overall_good",     "Overall practice experience")
res_qof      <- run_cs_did(panel_did_all, "qof_percent",       "QOF points %")
res_spend    <- run_cs_did(panel_did_all, "nhs_funding",      "NHS funding")



extract_att <- function(res, outcome){
  
  d <- res$att$DIDparams$data
  
  tibble(
    Outcome = outcome,
    ATT = res$simp$overall.att,
    SE = res$simp$overall.se,
    `95% CI` = sprintf("%.3f to %.3f",
                       res$simp$overall.att - 1.96*res$simp$overall.se,
                       res$simp$overall.att + 1.96*res$simp$overall.se),
    `P value` = 2*pnorm(-abs(res$simp$overall.att/res$simp$overall.se)),
    Practices = n_distinct(d$practice_id),
    `Takeover events` = n_distinct(d$practice_id[d$g!=Inf]),
    Observations = nrow(d)
  )
}

results_table <-
  bind_rows(
    extract_att(res_gp,  "GP FTE per 1,000 patients"),
    extract_att(res_nu,  "Nurse FTE per 1,000 patients"),
    extract_att(res_qof, "QOF points %"),
    extract_att(res_app, "Patient satisfaction with appointments"),
    extract_att(res_ovr, "Patient satisfaction overall")
  ) %>%
  mutate(
    ATT = sprintf("%.3f", ATT),
    `P value` = ifelse(`P value` < 0.001, "<0.001", sprintf("%.3f", `P value`))
  )

results_table %>%
  gt() %>%
  cols_label(
    Outcome = "Outcome", ATT = "ATT", `95% CI` = "95% CI", `P value` = "P",
    Practices = "Practices", `Takeover events` = "Takeovers",
    Observations = "Practice-years"
  )

####Annual effect sizes####

library(dplyr)
library(tibble)
library(purrr)
library(gt)

extract_event <- function(res, outcome) {
  dyn <- res$dyn
  
  tibble(
    Outcome = outcome,
    e       = dyn$egt,
    ATT     = dyn$att.egt,
    SE      = dyn$se.egt,
    crit    = dyn$crit.val.egt   # simultaneous critical value (≈1.96 if bootstrap off)
  ) %>%
    mutate(
      lo_pw   = ATT - 1.96 * SE,           # pointwise 95% CI
      hi_pw   = ATT + 1.96 * SE,
      lo_sim  = ATT - crit * SE,           # simultaneous 95% band (matches the plot)
      hi_sim  = ATT + crit * SE,
      p       = 2 * pnorm(-abs(ATT / SE))
    )
}

# Outcomes to include (same set as your overall table)
outcomes <- list(
  "GP FTE per 1,000 patients"              = res_gp,
  "Nurse FTE per 1,000 patients"           = res_nu,
  "QOF points %"                           = res_qof,
  "Patient satisfaction with appointments" = res_app,
  "Patient satisfaction overall"           = res_ovr
)

event_table_long <- imap_dfr(outcomes, ~ extract_event(.x, .y)) %>%
  mutate(
    Period = case_when(
      e < 0  ~ "Pre-takeover",
      TRUE   ~ "Post-takeover"
    ),
    Outcome = factor(Outcome, levels = names(outcomes))
  ) %>%
  arrange(Outcome, e)

event_table_long %>%
  mutate(
    `95% CI`  = ifelse(is.na(SE) | SE == 0, "Reference",
                       sprintf("%.3f to %.3f", lo_pw, hi_pw)),
    `P value` = case_when(
      is.na(SE) | SE == 0 ~ NA_character_,
      p < 0.0001          ~ "<0.0001",
      TRUE                ~ sprintf("%.4f", p)
    ),
    ATT = sprintf("%.3f", ATT),
    SE  = sprintf("%.3f", SE)
  ) %>%
  select(Outcome, `Years since takeover` = e, ATT, SE, `95% CI`, `P value`) %>%
  gt(groupname_col = "Outcome") %>%
  sub_missing(missing_text = "–") %>%
  tab_header(title = "Event-study estimates by year relative to takeover") %>%
  tab_footnote("ATTs are in standard-deviation units (outcomes z-scored). Pointwise 95% CIs shown; Callaway–Sant'Anna estimator with never-treated controls, multiplier-bootstrap SEs clustered by practice.")

event_table_wide <- event_table_long %>%
  mutate(cell = ifelse(is.na(SE) | SE == 0, "Ref",
                       sprintf("%.2f (%.2f to %.2f)", ATT, lo_pw, hi_pw))) %>%
  select(Outcome, e, cell) %>%
  tidyr::pivot_wider(names_from = e, values_from = cell, names_prefix = "e = ")

event_table_wide %>%
  gt() %>%
  tab_spanner(label = "Years relative to takeover",
              columns = starts_with("e = "))


####drop one provider each####
library(dplyr)
library(purrr)
library(tibble)
library(gt)
library(did)

# Provider name in the first observed year after takeover (g + 1 where available)
provider_lookup <- panel_did_all %>%
  filter(is.finite(g), g > 0, year > g) %>%
  group_by(practice_id) %>%
  slice_min(year, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(practice_id, takeover_provider = providername)

# Check: how many takeovers per provider (and any treated practices with no provider)
provider_lookup %>% count(takeover_provider, sort = TRUE)

panel_did_all <- panel_did_all %>%
  left_join(provider_lookup, by = "practice_id")

run_cs_did <- function(df, outcome, outcome_label,
                       control_group = "nevertreated",
                       drop_provider = NULL,
                       make_plots = TRUE) {
  
  # Drop every practice taken over by the named provider (never-treated stay in)
  if (!is.null(drop_provider)) {
    df <- df %>% filter(is.na(takeover_provider) | takeover_provider != drop_provider)
  }
  
  d <- df %>%
    select(practice_id, PRAC_CODE, year, g, all_of(outcome)) %>%
    filter(!is.na(.data[[outcome]]))
  
  set.seed(123)  # re-seed inside so each run is reproducible independently
  
  att <- att_gt(
    yname = outcome, tname = "year", idname = "practice_id", gname = "g",
    xformla = ~ 1, na.rm = TRUE, data = d, panel = TRUE,
    allow_unbalanced_panel = TRUE, control_group = control_group,
    est_method = "reg"
  )
  
  dyn  <- aggte(att, type = "dynamic", min_e = -4, max_e = 4, na.rm = TRUE)
  grp  <- aggte(att, type = "group",  na.rm = TRUE)
  simp <- aggte(att, type = "simple", na.rm = TRUE)
  
  out <- list(att = att, dyn = dyn, grp = grp, simp = simp)
  
  if (make_plots) {
    out$p_att <- ggdid(att, title = paste0("Group-time ATT: ", outcome_label))
    out$p_dyn <- ggdid(dyn, title = paste0("Event study: ", outcome_label))
    out$p_grp <- ggdid(grp, title = paste0("Cohort effects: ", outcome_label))
  }
  out
}

leave_one_provider_out <- function(df, outcome, outcome_label) {
  
  providers <- sort(unique(na.omit(df$takeover_provider)))
  
  one_run <- function(p) {
    res <- tryCatch(
      run_cs_did(df, outcome, outcome_label, drop_provider = p, make_plots = FALSE),
      error = function(e) NULL
    )
    if (is.null(res)) {
      return(tibble(Dropped = p, ATT = NA_real_, SE = NA_real_))
    }
    d <- res$att$DIDparams$data
    tibble(
      Dropped     = p,
      ATT         = res$simp$overall.att,
      SE          = res$simp$overall.se,
      Practices   = n_distinct(d$practice_id),
      Takeovers   = n_distinct(d$practice_id[d$g > 0 & is.finite(d$g)]),
      Observations = nrow(d)
    )
  }
  
  # Full-sample benchmark (nothing dropped)
  full <- run_cs_did(df, outcome, outcome_label, make_plots = FALSE)
  d0 <- full$att$DIDparams$data
  benchmark <- tibble(
    Dropped = "None (full sample)",
    ATT = full$simp$overall.att, SE = full$simp$overall.se,
    Practices = n_distinct(d0$practice_id),
    Takeovers = n_distinct(d0$practice_id[d0$g > 0 & is.finite(d0$g)]),
    Observations = nrow(d0)
  )
  
  bind_rows(benchmark, map_dfr(providers, one_run)) %>%
    mutate(
      lo = ATT - 1.96 * SE,
      hi = ATT + 1.96 * SE,
      p  = 2 * pnorm(-abs(ATT / SE)),
      Outcome = outcome_label
    )
}

loo_gp  <- leave_one_provider_out(panel_did_all, "gp_fte_per1k",     "GP FTE per 1,000 patients")
loo_nu  <- leave_one_provider_out(panel_did_all, "nurse_per1k",      "Nurse FTE per 1,000 patients")
loo_qof <- leave_one_provider_out(panel_did_all, "qof_percent",      "QOF points %")
loo_app <- leave_one_provider_out(panel_did_all, "appointment_good", "Patient satisfaction with appointments")
loo_ovr <- leave_one_provider_out(panel_did_all, "overall_good",     "Patient satisfaction overall")

loo_table <- bind_rows(loo_gp, loo_nu, loo_qof, loo_app, loo_ovr) %>%
  mutate(
    `95% CI`  = sprintf("%.3f to %.3f", lo, hi),
    `P value` = ifelse(p < 0.0001, "<0.0001", sprintf("%.4f", p)),
    ATT = sprintf("%.3f", ATT),
    SE  = sprintf("%.3f", SE)
  ) %>%
  select(Outcome, `Provider dropped` = Dropped, ATT, SE, `95% CI`, `P value`,
         Practices, Takeovers, Observations)

loo_table %>%
  gt(groupname_col = "Outcome") %>%
  sub_missing(missing_text = "–") %>%
  tab_header(title = "Leave-one-provider-out sensitivity analysis") %>%
  tab_footnote("Each row drops all practices taken over by the named provider (identified in the first year after takeover) and re-estimates the overall ATT. ATTs are in SD units.")
library(dplyr)
library(ggplot2)

loo_all <- bind_rows(loo_gp, loo_nu, loo_qof, loo_app, loo_ovr) %>%
  filter(!is.na(ATT)) %>%
  mutate(
    is_full = Dropped == "None (full sample)",
    Outcome = factor(Outcome, levels = c(
      "GP FTE per 1,000 patients", "Nurse FTE per 1,000 patients",
      "QOF points %", "Patient satisfaction with appointments",
      "Patient satisfaction overall"))
  )

# Full-sample estimate per outcome, drawn as a reference line
full_ref <- loo_all %>% filter(is_full) %>% select(Outcome, full_att = ATT)

# Order providers within each outcome by ATT, full sample at the top
plot_df <- loo_all %>%
  arrange(Outcome, is_full, ATT) %>%
  mutate(y = factor(paste(Dropped, Outcome, sep = "___"),
                    levels = unique(paste(Dropped, Outcome, sep = "___"))))

p_loo <- ggplot(plot_df, aes(x = ATT, y = y)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_vline(data = full_ref, aes(xintercept = full_att),
             colour = "#C0392B", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lo, xmax = hi, colour = is_full),
                 height = 0, linewidth = 0.5) +
  geom_point(aes(colour = is_full, shape = is_full), size = 2) +
  scale_colour_manual(values = c(`FALSE` = "grey20", `TRUE` = "#C0392B"), guide = "none") +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18), guide = "none") +
  scale_y_discrete(labels = function(x) sub("___.*$", "", x)) +
  facet_wrap(~ Outcome, scales = "free", ncol = 5) +
  labs(
    x = "Overall ATT (SD units, 95% CI)",
    y = "Provider dropped",
    caption = paste("Each point re-estimates the overall ATT after removing all practices taken over by the named provider.",
                    "Red diamond and line: full sample. Dashed line: no effect.", sep = "\n")
  ) +
  theme_classic(base_size = 10) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", hjust = 0),
    plot.caption = element_text(hjust = 0, size = 8),
    panel.grid.major.x = element_line(colour = "grey92")
  )

p_loo

####unadjusted results ####



library(dplyr)
library(modelsummary)
library(sandwich)

df <- master_df %>%
  mutate(
    ownership_category = relevel(factor(ownership_category), ref = "Independent"),
    year = factor(year),
    TOTAL_PATIENTS = TOTAL_PATIENTS/1000,
    across(
      c(TOTAL_GP_FTE_PER1K, NURSE_PER1K, QOF_percent, overall_good, appointment_good, resprate),
      ~ as.numeric(scale(.)),
      .names = "z_{.col}"
    )
  )



library(ordinal)

mods <- list(
  "GP FTE per 1,000" = lm(z_TOTAL_GP_FTE_PER1K ~ ownership_category  +year+locationlocalauthority,
                          data = df),
  "Nurses per 1,000" = lm(z_NURSE_PER1K ~ ownership_category + year+locationlocalauthority,
                          data = df),
  "QOF points" = lm(z_QOF_percent ~ ownership_category  +  year+locationlocalauthority,
                    data = df),
  "Overall good" = lm(z_overall_good ~ ownership_category    + year+locationlocalauthority,
                      data = df),
  "Appointment good" = lm(z_appointment_good ~ ownership_category   + year+locationlocalauthority,
                          data = df)
)

library(modelsummary)
library(sandwich)
library(lmtest)
library(dplyr)

# Clustered VCOV function
vcov_cluster <- function(model) {
  sandwich::vcovCL(model, cluster = ~PRAC_CODE)
}



library(modelsummary)
library(dplyr)
library(tidyr)
library(purrr)
library(gt)

labs <- c(
  ownership_categoryCorporation = "Corporate provider (ref Independent)"
)

names(mods) <- c("GP FTE per 1,000", "Nurses FTE per 1,000", "QOF points",
                 "Overall satisfaction", "Appointment satisfaction")

fmt_p <- function(p) {
  ifelse(p < 0.0001, "<0.0001",
         formatC(signif(p, 2), format = "fg", digits = 2, flag = "#"))
}

# Coefficient rows
coefs <- imap_dfr(mods, ~ get_estimates(.x, vcov = vcov_cluster) %>%
                    filter(term %in% names(labs)) %>%
                    transmute(model = .y, term,
                              coef = sprintf("%.2f (%.2f, %.2f)", estimate, conf.low, conf.high),
                              p = fmt_p(p.value))) %>%
  pivot_wider(names_from = model, values_from = c(coef, p), names_glue = "{model}__{.value}")

# Fit-statistic rows
gof <- imap_dfr(mods, ~ tibble(model = .y,
                               Num.Obs. = as.character(nobs(.x)),
                               R2 = sprintf("%.4f", summary(.x)$r.squared))) %>%
  pivot_longer(-model, names_to = "term", values_to = "coef") %>%
  mutate(p = "") %>%
  pivot_wider(names_from = model, values_from = c(coef, p), names_glue = "{model}__{.value}")

tab <- bind_rows(coefs, gof) %>%
  mutate(term = recode(term, !!!labs)) %>%
  select(term, all_of(c(t(outer(names(mods), c("__coef", "__p"), paste0)))))

# Build gt table
tab %>%
  gt(rowname_col = "term") %>%
  tab_spanner_delim(delim = "__") %>%
  cols_label(ends_with("__coef") ~ "Coef (95% CI)", ends_with("__p") ~ "p-value") %>%
  cols_align("center", -1) %>%
  tab_style(cell_text(weight = "bold"), cells_column_spanners()) %>%
  #tab_style(cell_borders("top", "black", px(1.5)), cells_stub(rows = term == "Num.Obs.")) %>%
  #tab_style(cell_borders("top", "black", px(1.5)), cells_body(rows = term == "Num.Obs.")) %>%
  tab_source_note("Outcomes are standardized to mean 0 and standard deviation 1.") %>%
  tab_source_note("Standard errors are clustered at GP practice level.") %>%
  tab_source_note("Year and region (Local Authority) fixed effects are included but not shown.") %>%
  tab_source_note("All models control for population and patient health at the beginning of time series (2013) (average life expectancy and QOF composite illness).") %>%
  tab_source_note("All models are linear regression models with continuous outcomes and either dummy or continuous explanatory variables.")


####end####
