library(rvest)
library(dplyr)

# set working directory
setwd(here::here("unifast-ia"))

url <- "https://www.unifast.gov.ph/hei-list.html"

library(stringr)

# The table body is filled by JavaScript from an inline `data` array,
# so html_table() returns only the header. Parse the array instead.
js <- read_html(url) %>%
  html_elements("script") %>%
  html_text() %>%
  str_subset("const data")

hei_df <- str_match_all(
  js[1],
  'regName:\\s*"([^"]*)",\\s*heiName:\\s*"((?:[^"\\\\]|\\\\.)*)",\\s*heiType:\\s*"([^"]*)"'
)[[1]] %>%
  .[, -1] %>%
  as.data.frame() %>%
  setNames(c("Region", "HEI Name", "HEI Type")) %>%
  filter(Region != "Region") # drop the embedded header row

write.csv(hei_df, "hei_list.csv", row.names = FALSE)


## -----------------------------------------------

## summary of the number of HEIs by region and type, as input for sampling
library(ggplot2)
library(forcats)

d <- hei_df %>%
  rename(region = Region, name = `HEI Name`, type = `HEI Type`) %>%
  mutate(
    type = case_when(
      str_to_upper(type) == "PRIVATE HEI" ~ "Private HEI",
      str_detect(type, "^SUC") ~ "SUC",
      TRUE ~ type
    ),
    region = str_squish(region),
    group = if_else(type %in% c("Private HEI", "SUC", "LUC"), type, "Other"),
    group = fct_relevel(group, "Private HEI", "SUC", "LUC", "Other")
  )

summary_region_type <- d %>% count(region, type, name = "n_heis")
write.csv(summary_region_type, "hei_summary_region_type.csv", row.names = FALSE)

## plots
theme_set(
  theme_minimal(base_size = 12) +
    theme(axis.text = element_text(face = "bold"),
          plot.title = element_text(face = "bold", hjust = 0.5)
    )
)

p1 <- d %>%
  count(type) %>%
  mutate(pct = n / sum(n)) %>%
  ggplot(aes(n, fct_reorder(type, n))) +
  geom_col(fill = "#2c7fb8") +
  geom_text(aes(label = sprintf("%s (%.1f%%)", n, 100 * pct)), hjust = -0.05) +
  scale_x_continuous(expand = expansion(mult = c(0, .4))) +
  labs(title = "HEIs under UniFAST by type", x = "Number of HEIs", y = NULL)

p2 <- d %>%
  count(region, group) %>%
  group_by(region) %>%
  mutate(total = sum(n)) %>%
  ungroup() %>%
  ggplot(aes(n, fct_reorder(region, total), fill = group)) +
  geom_col() +
  geom_text(aes(label = if_else(n >= 15, as.character(n), "")),
            position = position_stack(vjust = 0.5), size = 3) +
  geom_text(aes(x = total, label = total), hjust = -0.2, size = 3.5,
            check_overlap = TRUE) +
  scale_x_continuous(expand = expansion(mult = c(0, .1))) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "HEIs by region and type", x = "Number of HEIs", y = NULL, fill = NULL) +
  theme(legend.position = "bottom")

p3 <- d %>%
  count(region, group) %>%
  group_by(region) %>%
  mutate(p = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(group, fct_rev(region), fill = p)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = n), size = 3) +
  scale_fill_gradient(low = "#f7fbff", high = "#2171b5",
                      labels = scales::percent, name = "Share of region") +
  labs(title = "Type mix by region (cell = count)", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

## export plots
dir.create("plots", showWarnings = FALSE)
ggsave("plots/hei_by_type.png", p1, width = 8, height = 4.5, dpi = 300, bg = "white")
ggsave("plots/hei_by_region_type.png", p2, width = 8, height = 7, dpi = 300, bg = "white")
ggsave("plots/hei_type_mix_heatmap.png", p3, width = 8, height = 6, dpi = 300, bg = "white")
