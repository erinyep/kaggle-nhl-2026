suppressWarnings({
  library(nhlscraper)
  library(ggplot2)
  library(dplyr)
})

COL_ID      <- 21
GAMES_R1    <- c(2025030151, 2025030152, 2025030153, 2025030154)
GAMES_R2G1  <- c(2025030231)
ALL_GAMES   <- c(GAMES_R1, GAMES_R2G1)

# ── 1. Fetch all PBP + shifts ─────────────────────────────────────────────────
cat("Fetching play-by-play and shift data...\n")
all_pbp <- setNames(vector("list", length(ALL_GAMES)), as.character(ALL_GAMES))
fetch_game <- function(gid, max_tries = 4) {
  for (attempt in seq_len(max_tries)) {
    result <- tryCatch({
      pbp <- nhlscraper::gc_play_by_play(gid)
      pbp <- nhlscraper::calculate_expected_goals(pbp, model = 2)
      sc  <- suppressWarnings(nhlscraper::shift_chart(gid))
      nhlscraper::add_on_ice_players(pbp, sc)
    }, error = function(e) {
      cat(sprintf("    attempt %d failed: %s\n", attempt, conditionMessage(e)))
      NULL
    })
    if (!is.null(result)) return(result)
    Sys.sleep(3 * attempt)
  }
  stop(sprintf("Failed to fetch game %s after %d attempts", gid, max_tries))
}

for (gid in ALL_GAMES) {
  cat(sprintf("  game %s\n", gid))
  all_pbp[[as.character(gid)]] <- fetch_game(gid)
  Sys.sleep(1)
}

# ── 2. Rosters (names + positions) ───────────────────────────────────────────
cat("Fetching rosters...\n")
rosters <- bind_rows(lapply(ALL_GAMES, function(gid) {
  r <- nhlscraper::game_rosters(gid)
  r[r$teamId == COL_ID,
    c("playerId", "playerFirstName", "playerLastName", "positionCode")]
}))
rosters <- rosters[!duplicated(rosters$playerId), ]
rosters$name      <- paste(rosters$playerFirstName, rosters$playerLastName)
rosters$pos_group <- ifelse(rosters$positionCode == "G", "G",
                     ifelse(rosters$positionCode == "D", "D", "F"))

# ── 3. Stat computation function ──────────────────────────────────────────────
compute_gs <- function(pbp_list, n_games) {
  pbp <- bind_rows(pbp_list)

  shot_types <- c("goal", "shot-on-goal", "missed-shot", "blocked-shot")
  shots <- pbp[pbp$typeDescKey %in% shot_types, ]

  tally <- function(id_col, keep) {
    ids <- shots[[id_col]][keep & !is.na(shots[[id_col]])]
    as.data.frame(table(playerId = as.character(ids)), stringsAsFactors = FALSE)
  }

  goals <- tally("scoringPlayerId",  shots$typeDescKey == "goal")
  a1    <- tally("assist1PlayerId",  shots$typeDescKey == "goal")
  a2    <- tally("assist2PlayerId",  shots$typeDescKey == "goal")
  isf   <- tally("shootingPlayerId", shots$typeDescKey %in% c("goal","shot-on-goal") &
                                     shots$eventOwnerTeamId == COL_ID)
  blk   <- tally("blockingPlayerId", shots$typeDescKey == "blocked-shot" &
                                     shots$eventOwnerTeamId != COL_ID)

  pens  <- pbp[pbp$typeDescKey == "penalty", ]
  pend  <- as.data.frame(table(playerId = as.character(
    pens$drawnByPlayerId[!is.na(pens$drawnByPlayerId)])), stringsAsFactors = FALSE)
  pent  <- as.data.frame(table(playerId = as.character(
    pens$committedByPlayerId[!is.na(pens$committedByPlayerId)])), stringsAsFactors = FALSE)

  # On-ice 5v5 xGF / xGA
  fv5 <- shots[as.character(shots$situationCode) == "1551" & !is.na(shots$xG), ]
  fv5$for_ch <- sapply(fv5$playerIdsFor,     paste, collapse = ",")
  fv5$agt_ch <- sapply(fv5$playerIdsAgainst, paste, collapse = ",")

  skaters <- as.character(rosters$playerId[rosters$pos_group != "G"])
  on_ice <- bind_rows(lapply(skaters, function(pid) {
    xgf <- sum(fv5$xG[fv5$eventOwnerTeamId == COL_ID &
                      grepl(pid, fv5$for_ch, fixed = TRUE)], na.rm = TRUE)
    xga <- sum(fv5$xG[fv5$eventOwnerTeamId != COL_ID &
                      grepl(pid, fv5$agt_ch, fixed = TRUE)], na.rm = TRUE)
    data.frame(playerId = pid, onIce_xGF = xgf, onIce_xGA = xga,
               stringsAsFactors = FALSE)
  }))
  # Centre relative to team average, then scale
  on_ice$drive_off <- (on_ice$onIce_xGF - mean(on_ice$onIce_xGF)) * 0.3
  on_ice$drive_def <- -(on_ice$onIce_xGA - mean(on_ice$onIce_xGA)) * 0.3

  # Goalie GSAx (5v5 only)
  shots_vs <- fv5[fv5$eventOwnerTeamId != COL_ID & !is.na(fv5$goalieInNetId), ]
  goalies <- rosters$playerId[rosters$pos_group == "G"]
  goalie_gs <- bind_rows(lapply(as.character(goalies), function(gid_g) {
    f <- shots_vs[as.character(shots_vs$goalieInNetId) == gid_g, ]
    data.frame(playerId = gid_g,
               GSAx     = sum(f$xG, na.rm = TRUE) - sum(f$typeDescKey == "goal"),
               stringsAsFactors = FALSE)
  }))

  # Build skater stats frame, divide by n_games for per-game average
  base <- data.frame(playerId = skaters, stringsAsFactors = FALSE)
  mj <- function(base_df, raw_df, new_name) {
    raw_df$playerId  <- as.character(raw_df$playerId)
    raw_df[[new_name]] <- raw_df$Freq / n_games
    merge(base_df, raw_df[, c("playerId", new_name)], by = "playerId", all.x = TRUE)
  }
  s <- mj(base,  goals, "G")
  s <- mj(s,     a1,    "A1")
  s <- mj(s,     a2,    "A2")
  s <- mj(s,     isf,   "iSF")
  s <- mj(s,     blk,   "iBLK")
  s <- mj(s,     pend,  "iPEND")
  s <- mj(s,     pent,  "iPENT")
  s <- merge(s, on_ice[, c("playerId","drive_off","drive_def")], by="playerId", all.x=TRUE)
  s[is.na(s)] <- 0

  s$prod_off  <- 0.75*s$G + 0.70*s$A1 + 0.55*s$A2 + 0.15*s$iPEND
  s$prod_def  <- 0.05*s$iBLK - 0.15*s$iPENT
  s$drive_off <- round(s$drive_off / n_games, 3)
  s$drive_def <- round(s$drive_def / n_games, 3)
  s$GS        <- round(s$prod_off + s$drive_off + s$prod_def + s$drive_def, 2)

  s <- merge(s, rosters[, c("playerId","name","pos_group")], by="playerId", all.x=TRUE)

  # Goalie per-game
  goalie_gs$GSAx <- round(goalie_gs$GSAx / n_games, 3)
  goalie_gs <- merge(goalie_gs, rosters[, c("playerId","name","pos_group")],
                     by = "playerId", all.x = TRUE)

  list(skaters = s, goalies = goalie_gs)
}

# ── 4. Compute for each group ─────────────────────────────────────────────────
cat("Computing Game Score — R1 (avg/game)...\n")
r1  <- compute_gs(all_pbp[as.character(GAMES_R1)],   n_games = 4)
cat("Computing Game Score — R2G1...\n")
r2  <- compute_gs(all_pbp[as.character(GAMES_R2G1)], n_games = 1)

# ── 5. Build long plot data ───────────────────────────────────────────────────
to_long <- function(res, panel_label) {
  s <- res$skaters
  g <- res$goalies
  bind_rows(
    data.frame(name=s$name, pos_group=s$pos_group, GS=s$GS,
               component="Prod (OFF)",  value=s$prod_off, panel=panel_label),
    data.frame(name=s$name, pos_group=s$pos_group, GS=s$GS,
               component="Drive (OFF)", value=s$drive_off, panel=panel_label),
    data.frame(name=s$name, pos_group=s$pos_group, GS=s$GS,
               component="Prod (DEF)",  value=s$prod_def,  panel=panel_label),
    data.frame(name=s$name, pos_group=s$pos_group, GS=s$GS,
               component="Drive (DEF)", value=s$drive_def, panel=panel_label),
    data.frame(name=g$name, pos_group="G",          GS=g$GSAx,
               component="GSAx",        value=g$GSAx,      panel=panel_label)
  )
}

plot_df <- bind_rows(
  to_long(r1, "R1 vs LAK  (avg / game)"),
  to_long(r2, "R2G1 vs MIN")
)

# Player order based on R1 total GS
s1 <- r1$skaters; g1 <- r1$goalies
f_ord <- s1$name[s1$pos_group=="F"][order(-s1$GS[s1$pos_group=="F"])]
d_ord <- s1$name[s1$pos_group=="D"][order(-s1$GS[s1$pos_group=="D"])]
g_ord <- g1$name[order(-g1$GSAx)]
player_order <- c(rev(g_ord), rev(d_ord), rev(f_ord))

plot_df$name      <- factor(plot_df$name, levels = player_order)
plot_df$component <- factor(plot_df$component,
                            levels = c("Drive (DEF)","Prod (DEF)",
                                       "GSAx","Prod (OFF)","Drive (OFF)"))
plot_df$panel     <- factor(plot_df$panel,
                            levels = c("R1 vs LAK  (avg / game)", "R2G1 vs MIN"))

# Score labels per panel
label_df <- plot_df[!duplicated(paste(plot_df$name, plot_df$panel)),
                    c("name","panel","GS")]

# ── 6. Plot ───────────────────────────────────────────────────────────────────
bg       <- "#12121e"
txt      <- "#e0e0f0"
grid_col <- "#2a2a3e"

comp_colors <- c(
  "Prod (OFF)"  = "#4a9eca",
  "Drive (OFF)" = "#2ec4b6",
  "Prod (DEF)"  = "#e07b39",
  "Drive (DEF)" = "#c0392b",
  "GSAx"        = "#f5f5f5"
)

p <- ggplot(plot_df, aes(x = value, y = name, fill = component)) +
  geom_col(position = "stack", width = 0.72, color = NA) +
  geom_vline(xintercept = 0, color = txt, linewidth = 0.35) +
  geom_text(data = label_df,
            aes(x = -Inf, y = name, label = sprintf("%.2f", GS)),
            inherit.aes = FALSE, hjust = 1.1, size = 2.6,
            color = txt, fontface = "bold", family = "mono") +
  facet_wrap(~ panel, ncol = 2) +
  scale_fill_manual(
    values = comp_colors,
    breaks = c("Prod (OFF)","Drive (OFF)","Prod (DEF)","Drive (DEF)","GSAx"),
    labels = c(
      "Prod (OFF)"  = "Production OFF  [0.75G + 0.70A1 + 0.55A2 + 0.15iPEND]",
      "Drive (OFF)" = "Play Driving OFF  [on-ice 5v5 xGF vs avg]",
      "Prod (DEF)"  = "Production DEF  [0.05iBLK − 0.15iPENT]",
      "Drive (DEF)" = "Play Driving DEF  [on-ice 5v5 xGA vs avg]",
      "GSAx"        = "GSAx  [xGA − GA]"
    )
  ) +
  scale_x_continuous(expand = expansion(mult = c(0.2, 0.05))) +
  labs(
    title    = "Colorado Avalanche — 2026 Playoffs Game Score",
    subtitle = "Left: R1 vs LAK per-game average (4 games)   |   Right: R2G1 vs MIN",
    x = "Game Score (per game)", y = NULL, fill = NULL,
    caption = "Data: nhlscraper · Formula inspired by Dom Luszczyszyn (The Athletic)"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    plot.background    = element_rect(fill = bg, color = NA),
    panel.background   = element_rect(fill = bg, color = NA),
    strip.background   = element_rect(fill = "#1e1e32", color = NA),
    strip.text         = element_text(color = txt, face = "bold", size = 9.5),
    panel.grid.major.x = element_line(color = grid_col, linewidth = 0.3),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.text.y        = element_text(color = txt, size = 8, face = "bold"),
    axis.text.x        = element_text(color = txt, size = 7.5),
    axis.title.x       = element_text(color = txt, size = 8.5),
    plot.title         = element_text(color = txt, size = 13, face = "bold"),
    plot.subtitle      = element_text(color = "#8888aa", size = 8.5),
    plot.caption       = element_text(color = "#6666aa", size = 7.5),
    legend.background  = element_rect(fill = bg, color = NA),
    legend.text        = element_text(color = txt, size = 7.5),
    legend.position    = "bottom",
    legend.direction   = "vertical",
    plot.margin        = margin(12, 16, 8, 60)
  )

out <- "col_game_score_2026playoffs.png"
ggsave(out, plot = p, width = 14, height = 9, dpi = 150, bg = bg)
cat(sprintf("\nSaved: %s\n", out))
