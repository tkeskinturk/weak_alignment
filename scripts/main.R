
# - weak alignment between LR and issue positions across countries ----------- #
# - analysis ----------------------------------------------------------------- #

### note: this script
###       (a) analyzes how cultural & economic positions correlate with LR,
###       (b) analyzes the extent to which these correlations differ by CN.

# ---------------------------------------------------------------------------- #

rm(list = ls()) # clean-up

pacman::p_load(
  corrr,
  psych,
  hrbrthemes,
  ggrepel,
  patchwork,
  tidyverse)

# --- helpers
my_oka <-
  c("#82B2C0",
    "#F6C7B3",
    "#eebd64")
us_oka <- 
  c("#013364",
    "#cbcaca",
    "#cc0000")
theme_set(theme_ipsum_rc(
  grid = "XY",
  axis_title_size = 12,
  plot_margin =
    margin(10, 10, 10, 10)
))
`%nin%` = Negate(`%in%`)

# ---------------------------------------------------------------------------- #
# PART 1: PREPS -------------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- get data
d <- readRDS('data/evs-wvs.rds') |>
  ## select the variables of interest
  select(
    cntry,
    ## political ideology
    ideo = e033,
    ## preferences on economics
    e1 = e035,    ## income inequality
    e2 = e036,    ## private versus state ownership of business
    e3 = e037,    ## responsibilities of government
    e4 = e039,    ## private competition is good or harmful
    e5 = e224,    ## taxing the rich & subsidizing the poor
    e6 = e227,    ## people receiving state aid for unemployment
    e7 = e233a,   ## the state making people's incomes equal
    ## preferences on culture
    c1 = a124_02, ## having neighbors from different races
    c2 = a124_06, ## having neighbors who are immigrants/foreign
    c3 = c001,    ## right to a job across men and women
    c4 = c002,    ## employees more importance to nation than immigrants
    c5 = d059,    ## men make better political leaders than women
    c6 = e233,    ## women having similar rights as men
    c7 = f118     ## homosexuality is a justifiable practice
  ) |>
  ## clean-up the variables
  mutate(across(everything(), ~ ifelse(. < 0, NA_real_, .))) |>
  ## directional coding
  mutate(
    ## the leftier, the smaller
    e2 = 11 - e2,
    e3 = 11 - e3,
    e4 = 11 - e4,
    e5 = ifelse(e5 == 0, 1, e5),
    e5 = 11 - e5,
    e6 = ifelse(e6 == 0, 1, e6),
    e6 = 11 - e6,
    e7 = ifelse(e7 == 0, 1, e7),
    e7 = 11 - e7,
    c3 = recode(c3, '1' = 1, '2' = 3, '3' = 2),
    c3 = 4 - c3,
    c4 = recode(c4, '1' = 1, '2' = 3, '3' = 2),
    c4 = 4 - c4,
    c5 = 5 - c5,
    c6 = ifelse(c6 == 0, 1, c6),
    c6 = 11 - c6,
    c7 = 11 - c7
  )

# --- get country labels
d <- d |> 
  left_join(read.csv("data/country_macro.csv"), by = "cntry")

# ---------------------------------------------------------------------------- #
# PART 2: CORRS -------------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

# --- get correlations
c <- d |>
  ## go long
  pivot_longer(
    cols = -c(cntry, label, weird, ideo),
    names_to = "items",
    values_to = "y"
  ) |>
  drop_na() |>
  ## get correlations
  summarize(
    cor = corrr::correlate(ideo, y)$x,
    .by = c("cntry", "label", "weird", "items"),
    method = "spearman")

# --- plots

## economic beliefs
p1 <- c |>
  filter(items %in% c("e1",
                      "e2",
                      "e3",
                      "e4",
                      "e5",
                      "e6",
                      "e7")) |> 
  ggplot(aes(x = cor)) +
  geom_histogram(
    alpha = 0.7,
    fill = my_oka[1],
    col = "black",
    aes(y = after_stat(density)), 
    bins = 25) +
  labs(title = "Economic Alignment", x = "", y = "Density")

## cultural beliefs
p2 <- c |>
  filter(items %in% c("c1",
                      "c2",
                      "c3",
                      "c4",
                      "c5",
                      "c6",
                      "c7")) |> 
  ggplot(aes(x = cor)) +
  geom_histogram(
    alpha = 0.7,
    fill = my_oka[2],
    col = "black",
    aes(y = after_stat(density)), 
    bins = 25) +
  labs(title = "Cultural Alignment", x = "", y = "Density")

p1 + p2
ggsave(
  "output/mainA.png",
  w = 12,
  h =  4,
  units = "in",
  bg = "white",
  dpi = 500
)

# ---------------------------------------------------------------------------- #
# PART 3: ALIGNMENT ---------------------------------------------------------- #
# ---------------------------------------------------------------------------- #

c |>
  mutate(cor = abs(cor)) |>
  mutate(type = if_else(
    items %in% c("e1", "e2", "e3", "e4", "e5", "e6", "e7"),
    "economic",
    "cultural"
  )) |>
  summarize(y = mean(cor),
            .by = c("cntry", "label", "weird", "type")) |> 
  pivot_wider(names_from = "type", 
              values_from = "y") |> 
  ggplot(aes(x = economic,
             y = cultural)) +
  geom_point(size = 1.5, col = "#720500") +
  geom_text_repel(
    aes(label = label),
    family = "Arial Narrow",
    size = 3.5,
    max.overlaps = 12.5
  ) +
  geom_rug(length = unit(0.4, "cm")) +
  labs(x = "Economic Alignment",
       y = "Cultural Alignment") +
  scale_x_continuous(limits = c(0, 0.4),
                     breaks = c(0, 0.1, 0.2, 0.3, 0.4)) +
  scale_y_continuous(limits = c(0, 0.3), 
                     breaks = c(0, 0.1, 0.2, 0.3))
ggsave(
  "output/mainB.png",
  w = 8,
  h = 6,
  units = "in",
  bg = "white",
  dpi = 500
)

# ---------------------------------------------------------------------------- #
