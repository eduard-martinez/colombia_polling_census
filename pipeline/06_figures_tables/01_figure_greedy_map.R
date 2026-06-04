## R version 4.5.2
## Last run 13-05-26
## Capacity stopping criterion — example polling station, Bogota

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

sf_use_s2(FALSE)
dir_out <- "output/figures"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

##==: 1. Import data :==##
TARGET_STATION <- "709" 
TARGET_YEAR   <- 2018

stations <- import("output/databases/stations.parquet") %>%
            filter(year == TARGET_YEAR,
            !is.na(coord_x), !is.na(coord_y),
            is.na(excluded) | excluded != 1) %>%
            st_as_sf(coords = c("coord_x", "coord_y"), crs = 4326, remove = FALSE) %>%
            st_transform(3116)

mnz_sf  <- st_read("data/processed/03_census_blocks/filtered_blocks_2018.gpkg",
           quiet = TRUE)  %>%  st_transform(3116)

asig <- as.data.table(read_parquet(
        sprintf("data/processed/04_assignment/assignment_%d.parquet", TARGET_YEAR)))

census <- as.data.table(read_parquet(
          "data/processed/03_census_blocks/census_covars.parquet"))

##==: 2. Filter municipality and station :==##
mnz_bog <- mnz_sf[substr(mnz_sf$manz_ccnct, 1, 5) == "11001", ]

p_sta  <- stations[stations$station_id == TARGET_STATION, ]

stopifnot("TARGET_STATION has no row for TARGET_YEAR" = nrow(p_sta) == 1,
"TARGET station has no registered_voters"  = !is.na(p_sta$registered_voters))

cap          <- p_sta$registered_voters
station_name <- p_sta$polling_station_name

assigned <- asig[station_id == TARGET_STATION][order(distance_m)]
assigned[, ord     := .I]
assigned[, cum_pop := cumsum(population)]
assigned[, cum_pct := round(100 * cum_pop / cap, 1)]

##==: 3. Find first rejected block :==##
dists_all <- as.numeric(st_distance(mnz_bog, p_sta))
dist_df   <- data.frame(manz_ccnct = mnz_bog$manz_ccnct,
                        dist_m     = round(dists_all),
                        stringsAsFactors = FALSE)
dist_df   <- dist_df[order(dist_df$dist_m), ]
dist_df$assigned <- dist_df$manz_ccnct %in% assigned$block_code

blk14      <- head(dist_df[!dist_df$assigned, ], 1)
pop14      <- census[id == blk14$manz_ccnct & year == 2018, total_voting_age]
stopifnot("No census record for the first rejected block" = length(pop14) == 1)
cum14      <- assigned$cum_pop[nrow(assigned)] + pop14
pct14      <- round(100 * cum14 / cap, 1)
pct_before <- round(100 * abs(assigned$cum_pop[nrow(assigned)] - cap) / cap, 1)
pct_after  <- round(100 * (cum14 - cap) / cap, 1)

##==: 4. Assemble block dataset (assigned + first rejected + 2 gray) :==##
gray_blks <- head(dist_df[!dist_df$assigned, ], 3)[-1, ]

all_codes <- c(assigned$block_code, blk14$manz_ccnct, gray_blks$manz_ccnct)
mnz_sel   <- mnz_bog[mnz_bog$manz_ccnct %in% all_codes, ]

ord_map <- c(
          setNames(assigned$ord,      assigned$block_code),
          setNames(nrow(assigned)+1L, blk14$manz_ccnct),
          setNames(c(nrow(assigned)+2L, nrow(assigned)+3L), gray_blks$manz_ccnct))

status_map <- c(
              setNames(rep("accepted", nrow(assigned)), assigned$block_code),
              setNames("rejected", blk14$manz_ccnct),
              setNames(rep("gray", 2), gray_blks$manz_ccnct)
              )

mnz_sel$ord    <- ord_map[mnz_sel$manz_ccnct]
mnz_sel$status <- status_map[mnz_sel$manz_ccnct]

##==: 5. Palette :==##
col_acc <- "#27AE60"
col_rej <- "#E74C3C"
col_gry <- "grey65"
col_sta <- "#C0392B"

mnz_sel$clr <- case_when(
               mnz_sel$status == "accepted" ~ col_acc,
               mnz_sel$status == "rejected" ~ col_rej,
               TRUE                          ~ col_gry
               )

##==: 6. View extent :==##
p_xy   <- st_coordinates(p_sta)
bb     <- st_bbox(mnz_sel)

xlim_v <- c(bb["xmin"] -  15, bb["xmax"] + 120)
ylim_v <- c(bb["ymin"] -  10, bb["ymax"] + 100)

lpts    <- st_point_on_surface(mnz_sel)
lpts_df <- cbind(st_drop_geometry(lpts),
                 as.data.frame(st_coordinates(lpts))) %>%
           rename(cx = X, cy = Y)

cluster_ctr <- c(mean(lpts_df$cx), mean(lpts_df$cy))
lpts_labeled <- lpts_df %>%
                mutate(
                clr_lbl = case_when(
                status == "accepted" ~ col_acc,
                status == "rejected" ~ col_rej,
                TRUE                 ~ col_gry
                ),
                lbl  = sprintf("n=%d", ord),
                dx   = cx - cluster_ctr[1],
                dy   = cy - cluster_ctr[2],
                dlen = sqrt(dx^2 + dy^2) + 1e-6,
                nudge_x = (dx / dlen) * 28,
                nudge_y = (dy / dlen) * 28
                )

##==: 7. Fetch street tiles :==##
view_sf <- st_sf(geometry = st_sfc(
           st_polygon(list(matrix(c(xlim_v[1], ylim_v[1],
           xlim_v[2], ylim_v[1],
           xlim_v[2], ylim_v[2],
           xlim_v[1], ylim_v[2],
           xlim_v[1], ylim_v[1]), ncol = 2, byrow = TRUE))),
           crs = 3116))

tiles <- get_tiles(view_sf, provider = "CartoDB.PositronNoLabels", zoom = 16, crop = TRUE)

##==: 8. Map :==##
tema_map <- theme_void(base_size = 13) +
            theme(plot.margin = margin(2, 2, 2, 2), legend.position = "none")

map_plot <- ggplot() +
            geom_spatraster_rgb(data = tiles, maxcell = Inf) +
            geom_sf(data = mnz_sel, aes(fill = clr), color = "white",
            linewidth = 0.5, alpha = 0.82) +
            geom_label_repel(
            data          = lpts_labeled,
            aes(x = cx, y = cy, label = lbl, fill = clr_lbl),
            color         = "white",
            size          = 5,
            fontface      = "bold",
            label.padding = unit(0.18, "lines"),
            linewidth     = 0.3,
            segment.size  = 0,
            min.segment.length = Inf,
            nudge_x       = lpts_labeled$nudge_x,
            nudge_y       = lpts_labeled$nudge_y,
            box.padding   = 0.25,
            force         = 2,
            force_pull    = 1.5,
            max.overlaps  = Inf,
            xlim          = c(xlim_v[1], xlim_v[2]),
            ylim          = c(ylim_v[1], ylim_v[2]),
            seed          = 42
            ) +
            scale_fill_identity() +
            geom_sf(data = p_sta, shape = 23, size = 6, fill = col_sta,
            color = "white", stroke = 1.5) +
            annotate("label",
            x = p_xy[1] + 80, y = p_xy[2] + 70,
            label = sprintf("%s\ncap = %s", station_name, format(cap, big.mark = ",")),
            size = 5, fill = "white", color = col_sta, fontface = "bold",
            label.padding = unit(0.22, "lines"), linewidth = 0.4) +
            coord_sf(xlim = xlim_v, ylim = ylim_v, expand = FALSE) +
            tema_map

##==: 9. Standalone table :==##
tbl_df <- data.frame(
          Block      = sprintf("n = %d", c(assigned$ord, nrow(assigned)+1L)),
          `Dist (m)` = c(round(assigned$distance_m), blk14$dist_m),
          Pop        = c(assigned$population, pop14),
          `Cum. pop` = format(c(assigned$cum_pop, cum14), big.mark = ","),
          `Cum. %`   = paste0(c(assigned$cum_pct, pct14), "%"),
          Decision   = c(rep("Accept", nrow(assigned)), "Reject"),
          check.names = FALSE,
          stringsAsFactors = FALSE
          )

n_acc      <- nrow(assigned)
row_fills  <- c(rep("white", n_acc), "#FEE5E3")

tt <- ttheme_minimal(
      base_size = 9,
      core = list(
      fg_params = list(
      col      = c(rep("grey20", n_acc), col_rej),
      fontface = c(rep("plain",  n_acc), "bold"),
      hjust = 0.5, x = 0.5),
      bg_params = list(fill = row_fills, col = "grey85", lwd = 0.5)),
      colhead = list(
      fg_params = list(col = "white", fontface = "bold", hjust = 0.5, x = 0.5),
      bg_params = list(fill = "grey25", col = "white", lwd = 0.5)
      ))

tbl_grob <- tableGrob(tbl_df, rows = NULL, theme = tt)

tbl_plot <- ggplot() +
            annotation_custom(tbl_grob, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
            theme_void() +
            theme(plot.margin = margin(4, 4, 4, 4))

##==: 10. Export :==##
ggsave(file.path(dir_out, "Figure_1.png"),
       map_plot, width = 9, height = 8, dpi = 300)

ggsave(file.path(dir_out, "Figure_2.png"),
       tbl_plot, width = 4.2, height = 3.8, dpi = 300)
