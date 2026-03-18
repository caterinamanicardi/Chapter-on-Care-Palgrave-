library(ipumsr)
library(dplyr)
library(foreign)
library(tidyr)
library(Hmisc)
library(ggplot2)

setwd("C:/Users/manic/OneDrive/Desktop/Palgrave G&L Question/WD")

### Data import----
# Import data for paid hours (IPUMS-CPS 1962-2025 with no gaps)
ddi <- read_ipums_ddi("cps_00015.xml") # Hours worked last week (AHRSWORKT), CLASSWKR, YEAR, WTFINL, SEX, AGE, RACE, LABFORCE (= 2), OCC1950, IND1950
cps <- read_ipums_micro(ddi)

# Import data for unpaid hours (IPUMS-TIME USE 1965-66, 1975-76, 1985, 1992-95, 1998-99, 2000, 2003-2024)
ddi <- read_ipums_ddi("mtus_00003.xml") # ACT CHCARE, ACT UNDOM, ACT WORK, YEAR, PROPWT, SEX, AGE
atus <- read_ipums_micro(ddi)

# Import data for employment/lf participation (Labor Force Survey-Current Population Survey 1960-2024)
lfs <- read.csv("C:/Users/manic/OneDrive/Desktop/Palgrave G&L Question/WD/LFS CPS 1960-2024.csv") # Total, women, men's labor force participation rates

### Total paid work hours----
library(dplyr)
library(ggplot2)
library(Hmisc)   # for wtd.mean

# Keep 15+, in labor force, valid hours
cps_sub <- cps %>%
  mutate(AHRSWORKT = as.numeric(AHRSWORKT)) %>%  # if labelled
  filter(
    AGE >= 15,
    LABFORCE == 2,
    AHRSWORKT != 999,
    !is.na(AHRSWORKT),
    #!is.na(WTFINL),
    #WTFINL > 0
  )

# Mean hours by year
hours_overall <- cps_sub %>%
  group_by(YEAR) %>%
  summarise(
    paid_hours = mean(AHRSWORKT, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(group = "Overall")

# Mean hours by year and sex
hours_sex <- cps_sub %>%
  group_by(YEAR, SEX) %>%
  summarise(
    paid_hours = mean(AHRSWORKT, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    group = case_when(
      SEX == 1 ~ "Men",
      SEX == 2 ~ "Women",
      TRUE     ~ NA_character_
    )
  ) %>%
  select(-SEX)

# Combine overall + sex-specific
hours_all <- bind_rows(hours_overall, hours_sex)

# Plot all three series in the same plot
total_paid_hours <- ggplot(hours_all, aes(x = YEAR, y = paid_hours, color = group)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Year",
    y = "Mean weekly hours worked",
    color = "",
    title = "Paid hours worked last week (15+, in labor force)"
  ) +
  theme_minimal(base_size = 16)

ggsave("totalpaid.png", plot = total_paid_hours, width = 8, height = 6, dpi = 400)


### Total unpaid work hours----

# Keep relevant years (there are observations collected in different years, but they are not reliable)
valid_atus_years <- c(
  2024, 2023, 2022, 2021, 2020, 2019, 2018, 2017, 2016, 2015,
  2014, 2013, 2012, 2011, 2010, 2009, 2008, 2007, 2006, 2005,
  2004, 2003, 1998, 1995, 1993, 1985, 1975, 1965
)

# Compute the weighted mean of total unpaid work (child and adultcare + domestic work)
atus_unpaid <- atus %>%
  filter(
    YEAR %in% valid_atus_years,
    (ACT_CHCARE + ACT_UNDOM + ACT_CIVIC) / 60 <= 8   # drop total unpaid > 8 hrs/day (outliers)
  ) %>%
  group_by(YEAR) %>%
  summarise(
    unpaid_hours = weighted.mean(
      ACT_CHCARE + ACT_UNDOM + ACT_CIVIC,
      w = PROPWT,
      na.rm = TRUE
    ) / 60,
    .groups = "drop"
  ) %>%
  mutate(series = "Unpaid care (ATUS)")

# Filter for the components plot
atus_components <- atus %>%
  filter(YEAR %in% valid_atus_years) %>%
  group_by(YEAR) %>%
  summarise(
    Childcare          = weighted.mean(ACT_CHCARE, w = PROPWT, na.rm = TRUE) / 60,
    `Domestic work`    = weighted.mean(ACT_UNDOM,  w = PROPWT, na.rm = TRUE) / 60,
    `Civic activities` = weighted.mean(ACT_CIVIC,  w = PROPWT, na.rm = TRUE) / 60,
    n = n(),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols      = c(Childcare, `Domestic work`, `Civic activities`),
    names_to  = "component",
    values_to = "hours"
  )

# Have a look at the composition (plot)
atus_components_plot <- ggplot(atus_components,
                               aes(x = YEAR, y = hours, fill = component)) +
  geom_area(alpha = 0.85, position = "stack") +
  scale_fill_viridis_d(option = "D", end = 0.9) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(
    x     = "Year",
    y     = "Mean daily hours (unpaid)",
    fill  = "",
    title = "Composition of unpaid care work — ATUS (weighted)",
    subtitle = "Childcare (ACT_CHCARE) + Domestic (ACT_UNDOM) + Civic (ACT_CIVIC)"
  ) +
  theme_minimal(base_size = 16) +
  theme(legend.position = "bottom")

atus_components_plot

### Paid hours of care work by type of employer----
# Keep 15+, in labor force, care work, valid hours
cps_care <- cps %>%
  filter(
    AGE >= 15,
    LABFORCE == 2,
    AHRSWORKT != 999,
    !is.na(AHRSWORKT),
    IND1990 %in% c(761, 831, 832, 840, 842, 860, 862, 863, 870, 871), # Alternative def: IND1950 %in% c(868, 869, 888))
    CLASSWKR %in% c(21, 22, 23, 24, 25, 26, 27, 28) # Remove self-employed, armed forces and unpaid family worker
    #!is.na(WTFINL),
    #WTFINL > 0
    ) %>%
      mutate(
        AHRSWORKT = as.numeric(AHRSWORKT), 
        care_industry = case_when(
          IND1990 == 761 ~ "Private households",
          IND1990 == 831 ~ "Hospitals",
          IND1990 == 832 ~ "Nursing and personal care facilities",
          IND1990 == 840 ~ "Health services n.e.c.",
          IND1990 == 842 ~ "Elementary and secondary schools",
          IND1990 == 860 ~ "Educational services n.e.c.",
          IND1990 == 862 ~ "Child day care services",
          IND1990 == 863 ~ "Family child care homes",
          IND1990 == 870 ~ "Residential care facilities, without nursing",
          IND1990 == 871 ~ "Social services n.e.c."),
        worker_type = case_when(
          CLASSWKR %in% c(21, 22, 23) ~ "Private",
          CLASSWKR %in% c(24, 25, 26, 27, 28) ~ "Public")
      )

# Mean hours by year and worker type
hours_worker <- cps_care %>%
  group_by(YEAR, worker_type) %>%
  summarise(
    paid_hours = mean(AHRSWORKT, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!is.na(worker_type))  # Remove any unclassified

# Plot private vs public
care_paid_hours_employer <- ggplot(hours_worker, aes(x = YEAR, y = paid_hours, color = worker_type)) +
  geom_line() +
  geom_point() +
  scale_color_viridis_d(option = "D", end = 0.9) +
  labs(
    x = "Year",
    y = "Mean weekly hours worked",
    color = "",
    title = "Care paid hours worked last week by employer type (15+, in labor force)"
  ) +
  theme_minimal(base_size = 16)

ggsave("carepaid_employer.png", plot = care_paid_hours_employer, width = 8, height = 6, dpi = 400)

### Create the plot with double axis for paid + unpaid hours----
# Prepare CPS in long format
paid_long <- hours_worker %>%
  mutate(
    series = case_when(
      worker_type == "Private" ~ "Paid — Private sector",
      worker_type == "Public"  ~ "Paid — Public sector"
    ),
    group = "Paid (CPS)"
  ) %>%
  select(YEAR, series, group, value = paid_hours)

# Prepare ATUS in long format
unpaid_long <- atus_components %>%
  mutate(
    series = case_when(
      component == "Childcare"          ~ "Unpaid — Childcare",
      component == "Domestic work"      ~ "Unpaid — Domestic work",
      component == "Civic activities"   ~ "Unpaid — Civic & adult care"
    ),
    group = "Unpaid (ATUS)"
  ) %>%
  select(YEAR, series, group, value = hours)

# Scale factor: map unpaid (daily hrs) onto paid (weekly hrs) axis
max_paid   <- max(paid_long$value,   na.rm = TRUE)
max_unpaid <- max(unpaid_long$value, na.rm = TRUE)

k <- max_paid / max_unpaid   # multiply unpaid values by k before plotting

plot_data <- bind_rows(
  paid_long,
  unpaid_long %>% mutate(value = value * k)
)

#Palette: two families
#   Paid   → blue/teal family
#   Unpaid → orange/red family
pal_ref <- c(
  "Paid — Private sector"       = "#2166ac",   # royal blue
  "Paid — Public sector"        = "#4dac26",   # forest green  (reuse green family)
  "Unpaid — Childcare"          = "#e66101",   # burnt orange
  "Unpaid — Domestic work"      = "#d4b021",   # amber/gold
  "Unpaid — Civic & adult care" = "#a6611a"    # brown-orange
)

lty <- c(
  "Paid — Private sector"       = "solid",
  "Paid — Public sector"        = "solid",
  "Unpaid — Childcare"          = "dashed",
  "Unpaid — Domestic work"      = "dashed",
  "Unpaid — Civic & adult care" = "dashed"
)

shp <- c(
  "Paid — Private sector"       = 16,
  "Paid — Public sector"        = 17,
  "Unpaid — Childcare"          = 16,
  "Unpaid — Domestic work"      = 17,
  "Unpaid — Civic & adult care" = 15
)

care_dual_plot <- ggplot(plot_data,
                         aes(x = YEAR, y = value,
                             color = series, linetype = series, shape = series)) +
  geom_line(linewidth = 0.85) +
  geom_point(size = 2.5) +
  annotate("rect", xmin = 1962, xmax = 2001,
           ymin = -Inf, ymax = Inf,
           fill = "grey90", alpha = 0.4) +
  annotate("text", x = 1981, y = Inf,
           label = "Pre-2003 ATUS\n(sparse years)",
           vjust = 1.4, size = 3.2,
           family = "Palatino Linotype", color = "grey45") +
  scale_y_continuous(
    name     = "Mean weekly hours worked (paid, CPS)",
    sec.axis = sec_axis(
      transform = ~ . / k,
      name      = "Mean daily hours of unpaid work (ATUS)"
    )
  ) +
  scale_x_continuous(
    breaks = c(seq(1965, 2020, by = 5), 2024)
  ) +
  scale_color_manual(values = pal_ref,
                     guide  = guide_legend(ncol = 2, title = NULL)) +
  scale_linetype_manual(values = lty,
                        guide  = guide_legend(ncol = 2, title = NULL)) +
  scale_shape_manual(values = shp,
                     guide  = guide_legend(ncol = 2, title = NULL)) +
  labs(
    x        = "Year",
    title    = "Paid and unpaid care work over time",
    subtitle = paste0(
      "CPS: care industry workers (15+, in labour force, excl. self-employed)\n",
      "ATUS: childcare + domestic work + civic & adult care (population weighted)"
    )
  ) +
  theme_classic(base_size = 14, base_family = "Palatino Linotype") +
  theme(
    # Axes
    axis.text.x        = element_text(angle = 45, hjust = 1, size = 11),
    axis.text.y        = element_text(size = 11),
    axis.title.y.left  = element_text(size = 12),
    axis.title.y.right = element_text(size = 12),
    axis.line          = element_line(color = "black", linewidth = 0.4),
    # Grid: only horizontal minor lines like the reference
    panel.grid.major.y = element_line(color = "grey88", linewidth = 0.4),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    # Legend
    legend.position    = "bottom",
    legend.key.width   = unit(2, "cm"),
    legend.text        = element_text(size = 11),
    legend.key         = element_rect(fill = "white", color = NA),
    # Titles
    plot.title         = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle      = element_text(size = 10, color = "grey35", hjust = 0.5),
    # Background
    plot.background    = element_rect(fill = "white", color = NA),
    panel.background   = element_rect(fill = "white", color = NA)
  )

care_dual_plot

### Public and private care workers over total workforce----
# Total employed from full CPS
total_emp <- cps %>%
  filter(
    AGE >= 15,
    LABFORCE == 2,
    CLASSWKR %in% c(21, 22, 23, 24, 25, 26, 27, 28)
  ) %>%
  group_by(YEAR) %>%
  summarise(total_employed = n(), .groups = "drop")

# Care workers by type
care_share <- cps_care %>%
  filter(!is.na(worker_type)) %>%
  group_by(YEAR, worker_type) %>%
  summarise(care_count = n(), .groups = "drop") %>%
  left_join(total_emp, by = "YEAR") %>%
  mutate(share = care_count / total_employed * 100)

# Plot both series
care_share_plot <- ggplot(care_share, aes(x = YEAR, y = share, color = worker_type)) +
  geom_line() +
  geom_point() +
  scale_color_viridis_d(option = "D", end = 0.9) +
  labs(
    x = "Year",
    y = "% of total employment",
    color = "",
    title = "Care workers as % of total employment by employer type (15+, in labor force)"
  ) +
  theme_minimal(base_size = 16)

ggsave("care_share_employer.png", plot = care_share_plot, width = 8, height = 6, dpi = 400)


### Incidence of care workers by sex over total workforce----
library(dplyr)
library(tidyr)

cps <- cps %>% filter(YEAR > 1967)

# Base workforce
cps_workforce <- cps %>%
  mutate(AHRSWORKT = as.numeric(AHRSWORKT)) %>%
  filter(
    AGE >= 15,
    LABFORCE == 2,
    AHRSWORKT != 999,
    !is.na(AHRSWORKT)
  )

table(cps_workforce$CLASSWKR)

# Flag care workers inside the workforce
cps_workforce <- cps_workforce %>%
  mutate(is_care = IND1990 %in% c(761, 831, 832, 840, 842, 860, 862, 863, 870, 871)
         ) # Alternative def: IND1950 %in% c(868, 869, 888))


# Label sex for the plot
sex_label <- function(x) dplyr::case_when(
  x == 1 ~ "Men",
  x == 2 ~ "Women",
  TRUE   ~ NA_character_
)

# Incidence by year (overall)
inc_overall <- cps_workforce %>%
  group_by(YEAR) %>%
  summarise(
    total_workers = n(),
    care_workers  = sum(is_care, na.rm = TRUE),
    incidence     = care_workers / total_workers,
    .groups = "drop"
  ) %>%
  mutate(group = "Overall")

# Incidence by year and sex
inc_sex <- cps_workforce %>%
  filter(SEX %in% c(1, 2)) %>%
  group_by(YEAR, SEX) %>%
  summarise(
    total_workers = n(),
    care_workers  = sum(is_care, na.rm = TRUE),
    incidence     = care_workers / total_workers,
    .groups = "drop"
  ) %>%
  mutate(group = sex_label(SEX)) %>%
  select(-SEX)

# Combine
inc_all <- bind_rows(inc_overall, inc_sex)

# Plot
care_incidence_plot <- ggplot(inc_all, 
                              aes(x = YEAR, y = incidence, color = group)) +
  geom_line() +
  geom_point() +
  scale_color_viridis_d(option = "A", end = 0.9) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    x = "Year",
    y = "% of total workforce",
    color = "",
    title = "Incidence of care workers (15+, in labor force)"
  ) +
  theme_minimal(base_size = 16)

ggsave("incidencecarework.png", plot = care_incidence_plot, width = 8, height = 6, dpi = 400)

### Composition of the care workforce by sex and race while controlling for wlfp and mlfp----

# Prepare the CPS data
care_race_sex <- cps_care %>%
  filter(
    !is.na(worker_type),
    RACE != 999,
    SEX  %in% c(1, 2)
  ) %>%
  mutate(
    group = case_when(
      SEX == 2 & RACE == 100 ~ "White women",
      SEX == 2 & RACE != 100 ~ "Nonwhite women",
      SEX == 1 & RACE == 100 ~ "White men",
      SEX == 1 & RACE != 100 ~ "Nonwhite men"
    ),
    group    = factor(group, levels = c("Nonwhite women", "White women",
                                        "Nonwhite men",   "White men")),
    sex_side = if_else(grepl("women", group), "Women", "Men")
  ) %>%
  group_by(YEAR, group, sex_side) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(YEAR) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

# LFP by sex from LFS
lfp <- lfs %>%
  filter(
    classif1.label == "Age (Youth, adults): 15-64",
    sex.label %in% c("Female", "Male")
  ) %>%
  select(YEAR = time, sex_side = sex.label, lfp = obs_value) %>%
  mutate(
    YEAR     = as.integer(YEAR),
    sex_side = recode(sex_side, "Female" = "Women", "Male" = "Men")
  )

# Palette
bar_pal <- c(
  "White women"    = "#c94040",
  "Nonwhite women" = "#2166ac",
  "White men"      = "#4dac26",
  "Nonwhite men"   = "#e08214"
)

line_pal <- c(
  "Women" = "#800026",
  "Men"   = "#1a6e1a"
)

# Offset years so women bar and men bar sit side by side
bar_width  <- 0.35          # width of each stacked bar
bar_offset <- bar_width / 2 # shift left/right by half a bar

care_race_sex <- care_race_sex %>%
  mutate(YEAR_dodge = if_else(sex_side == "Women",
                              YEAR - bar_offset,
                              YEAR + bar_offset))

# Plot
care_race_4groups_plot <- ggplot() +
  geom_col(
    data     = care_race_sex,
    aes(x = YEAR_dodge, y = pct, fill = group, group = group),
    position = position_stack(),
    width    = bar_width,
    alpha    = 0.9
  ) +
  geom_line(
    data      = lfp,
    aes(x = YEAR, y = lfp, color = sex_side, group = sex_side),
    linewidth = 1.1
  ) +
  geom_point(
    data = lfp,
    aes(x = YEAR, y = lfp, color = sex_side),
    size = 2.5
  ) +
  scale_fill_manual(
    values = bar_pal,
    guide  = guide_legend(order = 1, title = "Care worker group",
                          title.position = "top", nrow = 2)
  ) +
  scale_color_manual(
    values = line_pal,
    guide  = guide_legend(order = 2, title = "LFP rate (15–64)",
                          title.position = "top", nrow = 1)
  ) +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%"),
    limits = c(0, 100)
  ) +
  scale_x_continuous(breaks = seq(1960, 2030, by = 10)) +
  labs(
    x        = "Year",
    y        = "% of total care workforce",
    title    = "Composition of care workers by race and sex"
  ) +
  theme_classic(base_size = 14, base_family = "Palatino Linotype") +
  theme(
    axis.text.x        = element_text(angle = 45, hjust = 1),
    panel.grid.major.y = element_line(color = "grey88", linewidth = 0.4),
    legend.position    = "bottom",
    legend.box         = "vertical",
    legend.title       = element_text(face = "bold", size = 11),
    legend.key.width   = unit(1.2, "cm"),
    plot.title         = element_text(face = "bold", hjust = 0.5)
  )

care_race_4groups_plot

ggsave("care_race_4groups.png", plot = care_race_4groups_plot,
       width = 12, height = 6, dpi = 400)