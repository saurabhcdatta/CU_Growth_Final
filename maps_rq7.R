###############################################################################
# maps_rq7.R  --  Maps 18-19: New and departing rural credit unions
#
# Rural Credit Unions Study | ROAD Act Sec. 909 | NCUA OCE
#
# WHAT EACH MAP SAYS
#   Map 18  Where rural credit unions left, and where new ones started, 2011-2025.
#           Orange circles = rural credit unions that left (sized by how many, per
#           county; charter conversions taken out -- they did not really leave).
#           Teal diamonds = the genuine rural start-ups, labelled with the year.
#   Map 19  Rural counties that lost credit union headquarters, 2011 -> latest.
#           Lost all / fewer / same or more / none in either year.
#
# REQUIRES  maps.R run through MAP 9 in this session (cty_sf, st_sf, cent_dt, K
#           with rural24, TH, sv, palette), and rq7.R run in the same session
#           (spell with late_reason/old_number, p = the FULL panel from 7.0b, QZ,
#           q_lab). Run rq7.R AFTER maps.R: rq7.R sets p and QZ for itself.
#
# NOTE  Everything is by HEADQUARTERS county. A county that lost its last
#       headquarters may still have a branch -- maps 1-4 show offices.
###############################################################################

suppressPackageStartupMessages({ library(data.table); library(dplyr); library(ggplot2); library(sf) })
stopifnot("run maps.R through MAP 9 first" = exists("cty_sf") && exists("cent_dt") && exists("K") && "rural24" %in% names(K))
stopifnot("run rq7.R first (it builds spell and the full panel p)" = exists("spell") && exists("p") && "late_reason" %in% names(spell))
stopifnot("p must be the full panel from rq7.R block 7.0b" = min(p$assets_tot, na.rm = TRUE) < 1e6)

Y1 <- 2011L; Y2 <- q_year(QZ) - 1L                       # full years, as on the slide
CAP7 <- function(extra = "") paste(strwrap(paste0(
  "Rural = county neither in nor adjacent to a metro area (12 CFR 1026.35, via USDA-ERS 2024 Urban Influence Codes). ",
  "Federally insured credit unions of every size, by headquarters county. ", extra, " Preliminary."), width = 165), collapse = "\n")
## colours -- set here so this script does not depend on which version of maps.R ran
## (same values as the colour-blind-safe palette in maps.R)
C_NONRURAL <- "#F2F2F2"; C_CTY <- "#FFFFFF"; C_STATE <- "#4A5A62"; C_NOOFFICE <- "#D94801"
C_START <- "#0E4C55"                                      # start-ups: the teal used on the RQ7 slides
C_LEFT  <- "#E6550D"                                      # credit unions that left: strong orange
C_FEWER <- "#FDAE6B"                                      # fewer headquarters: mid orange
C_SAME  <- "#08519C"                                      # same or more: dark blue
C_NONE  <- "#BFC6C9"                                      # no headquarters either year: grey
C_RURAL <- "#D9C9A3"                                      # rural county background (as map 17)

## theme and save helper, in case maps.R did not define them in this session
if (!exists("TH")) TH <- theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15, hjust = 0),
        plot.subtitle = element_text(size = 10.5, colour = "#5B6B72", hjust = 0),
        plot.caption = element_text(size = 8, colour = "#5B6B72", hjust = 0),
        legend.position = "bottom", legend.direction = "horizontal", legend.box = "horizontal",
        legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5),
        legend.key.size = unit(0.4, "cm"), plot.margin = margin(8, 8, 8, 8))
if (!exists("MAP_DIR")) { MAP_DIR <- file.path(OUT_DIR, "maps"); dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE) }
if (!exists("sv")) sv <- function(p, name) ggsave(file.path(MAP_DIR, paste0(name, ".png")), p, width = 11, height = 7.6, dpi = 300, bg = "white")

## ---- 18.1  rural credit unions that left, by county ------------------------------
## county = where the credit union last reported; conversions (an old number that
## reappears under a new number) are taken out -- the credit union did not leave
last_fips <- p %>% arrange(qidx) %>% group_by(cu_number) %>% summarise(fips_last = last(fips), .groups = "drop")
converted <- unique(na.omit(spell$old_number))
left <- spell %>% filter(exited, rural_last == 1L, exit_year >= Y1, exit_year <= Y2) %>%
  left_join(last_fips, by = "cu_number") %>%
  mutate(conversion = cu_number %in% converted)
cat(sprintf("Rural credit unions that left, %d-%d: %d, of which charter conversions: %d -> genuine departures: %d\n",
            Y1, Y2, nrow(left), sum(left$conversion), sum(!left$conversion)))          ## LOOK -- 293 in total
left <- left %>% filter(!conversion)
left_cty <- left %>% count(fips = fips_last, name = "n_left") %>%
  inner_join(as_tibble(cent_dt), by = "fips")                                          # territories drop here
cat("Counties with a departure:", nrow(left_cty), "| most in one county:", max(left_cty$n_left), "\n")   ## LOOK

## ---- 18.2  the genuine rural start-ups ---------------------------------------------
starts <- spell %>% filter(new_charter, rural_first == 1L) %>%
  transmute(cu_number, fips = fips_first, entry_year, still_open = !exited) %>%
  inner_join(as_tibble(cent_dt), by = "fips") %>%
  mutate(lab = paste0(entry_year, ifelse(still_open, "", " (closed)")))
print(starts)                                                                           ## LOOK -- 4 rows

## ---- 18.3  map 18 -------------------------------------------------------------------
B18 <- K[, .(fips, base = fifelse(rural24 == 1L, "Rural county", "Non-rural county"))]
B18[, base := factor(base, levels = c("Non-rural county", "Rural county"))]
M18 <- merge(cty_sf, B18, by = "fips", all.x = TRUE)
n_left <- sum(left_cty$n_left); n_start <- nrow(starts)

p18 <- ggplot() +
  geom_sf(data = M18, aes(fill = base), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  geom_point(data = left_cty[order(-left_cty$n_left), ], aes(X, Y, size = n_left),
             shape = 21, fill = C_LEFT, colour = "white", stroke = 0.3, alpha = 0.85) +
  geom_point(data = starts, aes(X, Y, shape = "Genuine start-up (year it first reported)"),
             fill = C_START, colour = "white", size = 5.5, stroke = 0.8) +
  geom_label(data = starts, aes(X, Y, label = lab), nudge_y = 75000, size = 3.2, fontface = "bold",
             colour = C_START, fill = "white", label.size = 0, label.padding = unit(0.12, "lines")) +
  scale_fill_manual(values = c("Non-rural county" = C_NONRURAL, "Rural county" = C_RURAL), name = NULL, na.value = C_NONRURAL) +
  scale_size_area(max_size = 8, breaks = c(1, 2, 4), name = "Rural credit unions that left, per county") +
  scale_shape_manual(values = c("Genuine start-up (year it first reported)" = 23), name = NULL) +
  labs(title = sprintf("%d rural credit unions left between %d and %d. %d new ones started.", n_left, Y1, Y2, n_start),
       subtitle = paste0("Orange circles: rural credit unions that closed or merged away, by the county where they last reported (charter conversions excluded).\n",
                         "Teal diamonds: genuinely new rural credit unions (opened no earlier than the year before their first report)."),
       caption = CAP7("Left = last call report before the panel ends; mergers and liquidations together.")) +
  TH + guides(fill = guide_legend(order = 1, override.aes = list(colour = "grey70")),
              shape = guide_legend(order = 2, override.aes = list(size = 4)),
              size = guide_legend(order = 3, title.position = "top", nrow = 1))
sv(p18, "map18_rural_exits_and_startups")

## ---- 19.1  headquarters per rural county, first quarter of 2011 vs latest ------------
q0 <- Y1 * 4L + 1L
hq0 <- p %>% filter(qidx == q0) %>% count(fips, name = "hq_2011")
hq1 <- p %>% filter(qidx == QZ) %>% count(fips, name = "hq_now")
K19 <- as_tibble(K) %>% filter(rural24 == 1L) %>% select(fips) %>%
  left_join(hq0, by = "fips") %>% left_join(hq1, by = "fips") %>%
  mutate(across(c(hq_2011, hq_now), ~ coalesce(.x, 0L)),
         change = case_when(hq_2011 == 0L & hq_now == 0L ~ "No headquarters in either year",
                            hq_2011 >  0L & hq_now == 0L ~ "Lost all its headquarters",
                            hq_now < hq_2011             ~ "Fewer headquarters",
                            TRUE                         ~ "Same or more"))
LV19 <- c("Lost all its headquarters", "Fewer headquarters", "Same or more", "No headquarters in either year")
K19$change <- factor(K19$change, levels = LV19)
print(table(K19$change))                                                                 ## LOOK
cat("Rural headquarters:", sum(K19$hq_2011), "in", q_lab(q0), "->", sum(K19$hq_now), "in", q_lab(QZ), "\n")   ## LOOK

## ---- 19.2  map 19 -------------------------------------------------------------------
COL19 <- c("Lost all its headquarters" = C_NOOFFICE, "Fewer headquarters" = C_FEWER,
           "Same or more" = C_SAME, "No headquarters in either year" = C_NONE)
M19 <- merge(cty_sf, K19, by = "fips", all.x = TRUE)
M19$change <- factor(ifelse(is.na(M19$change), "Non-rural county", as.character(M19$change)), levels = c(LV19, "Non-rural county"))
n_lost <- sum(K19$change == "Lost all its headquarters"); n_had <- sum(K19$hq_2011 > 0L)

p19 <- ggplot() +
  geom_sf(data = M19, aes(fill = change), colour = C_CTY, linewidth = 0.05) +
  geom_sf(data = st_sf, fill = NA, colour = C_STATE, linewidth = 0.3) +
  scale_fill_manual(values = c(COL19, "Non-rural county" = C_NONRURAL), name = NULL, drop = FALSE) +
  labs(title = sprintf("%d of the %d rural counties with a credit union headquarters in %d had none by %s",
                       n_lost, n_had, Y1, q_lab(QZ)),
       subtitle = sprintf("Rural credit union headquarters fell from %s to %s. Headquarters only: a county that lost its last headquarters may still have a branch (maps 1-4).",
                          format(sum(K19$hq_2011), big.mark = ","), format(sum(K19$hq_now), big.mark = ",")),
       caption = CAP7(sprintf("Headquarters counted in %s and %s.", q_lab(q0), q_lab(QZ)))) +
  TH + guides(fill = guide_legend(nrow = 1, override.aes = list(colour = "grey70")))
sv(p19, "map19_rural_counties_losing_hq")

## ---- 19.3  for the notes: did the counties that lost all still have a branch? -----------
if (exists("oz") && all(c("fips", "offices") %in% names(oz))) {
  lost <- K19 %>% filter(change == "Lost all its headquarters") %>% left_join(as_tibble(oz) %>% select(fips, offices), by = "fips")
  cat("Of the", nrow(lost), "counties that lost all headquarters,", sum(coalesce(lost$offices, 0L) > 0L),
      "still have a credit union office (a branch of a credit union based elsewhere).\n")   ## LOOK
}
cat("Maps 18 and 19 written to", MAP_DIR, "\n")
