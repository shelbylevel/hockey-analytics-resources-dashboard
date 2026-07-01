library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(ggplot2)
library(DT)
library(ISAR)

# ── Pre-load all hockey datasets at startup ───────────────────────────────────

data("nhl_data_hockey_reference", package = "ISAR")
data("nhl_team_stats_2021", package = "ISAR")
data("nhl_team_stats_2022", package = "ISAR")
data("avs_roster_2021", package = "ISAR")
data("avs_roster_2022", package = "ISAR")
data("avs_stats_2021", package = "ISAR")
data("avs_stats_2022", package = "ISAR")
data("dk_edm_col", package = "ISAR")
data("dk_bos_buf", package = "ISAR")
data("dk_nyr_car", package = "ISAR")

# ── Derived / cleaned datasets ────────────────────────────────────────────────

# 1. NHL team stats 2022-23 — cleaned column names for display
nhl_teams_clean <- nhl_team_stats_2022 |>
  select(
    Team = team_name,
    GP = stat_games_played,
    W = stat_wins,
    L = stat_losses,
    OT = stat_ot,
    Pts = stat_pts,
    `Pts%` = stat_pt_pctg,
    `GF/GP` = stat_goals_per_game,
    `GA/GP` = stat_goals_against_per_game,
    `PP%` = stat_power_play_percentage,
    `PK%` = stat_penalty_kill_percentage,
    `S/GP` = stat_shots_per_game,
    `SV%` = stat_save_pctg,
    `S%` = stat_shooting_pctg
  ) |>
  arrange(desc(Pts))

# 2. NHL team stats 2021-22 — same shape for comparison exercises
nhl_teams_2021_clean <- nhl_team_stats_2021 |>
  select(
    Team = team_name,
    GP = stat_games_played,
    W = stat_wins,
    L = stat_losses,
    OT = stat_ot,
    Pts = stat_pts,
    `Pts%` = stat_pt_pctg,
    `GF/GP` = stat_goals_per_game,
    `GA/GP` = stat_goals_against_per_game,
    `PP%` = stat_power_play_percentage,
    `PK%` = stat_penalty_kill_percentage,
    `S/GP` = stat_shots_per_game,
    `SV%` = stat_save_pctg,
    `S%` = stat_shooting_pctg
  ) |>
  arrange(desc(Pts))

# 3. Colorado Avalanche roster + player stats 2022-23 (skaters only, one season)
avs_skaters <- avs_roster_2022 |>
  inner_join(
    avs_stats_2022 |>
      filter(season_start == 2022, !is.na(stat_goals)) |>
      select(
        person_id,
        GP = stat_games,
        G = stat_goals,
        A = stat_assists,
        Pts = stat_points,
        `+/-` = stat_plus_minus,
        SOG = stat_shots,
        `S%` = stat_shot_pct,
        Hits = stat_hits,
        Blk = stat_blocked,
        PPG = stat_power_play_goals,
        PPP = stat_power_play_points,
        TOI = stat_time_on_ice
      ),
    by = "person_id"
  ) |>
  filter(position_abbreviation != "G") |>
  select(
    Player = person_full_name,
    `#` = jersey_number,
    Pos = position_abbreviation,
    GP,
    G,
    A,
    Pts,
    `+/-`,
    SOG,
    `S%`,
    Hits,
    Blk,
    PPG,
    PPP,
    TOI
  ) |>
  arrange(desc(Pts))

# 4. Colorado Avalanche goalie stats 2022-23
avs_goalies <- avs_roster_2022 |>
  inner_join(
    avs_stats_2022 |>
      filter(season_start == 2022, !is.na(stat_wins)) |>
      select(
        person_id,
        GP = stat_games,
        W = stat_wins,
        L = stat_losses,
        OT = stat_ot,
        GAA = stat_goal_against_average,
        `SV%` = stat_save_percentage,
        SO = stat_shutouts,
        SA = stat_shots_against,
        GA = stat_goals_against,
        Saves = stat_saves
      ),
    by = "person_id"
  ) |>
  filter(position_abbreviation == "G") |>
  select(
    Player = person_full_name,
    `#` = jersey_number,
    GP,
    W,
    L,
    OT,
    GAA,
    `SV%`,
    SO,
    SA,
    GA,
    Saves
  ) |>
  arrange(desc(W))

# 5. Multi-season NHL skater data (2019–2023, min 20 GP) — good for joins/trends
nhl_skaters_multi <- nhl_data_hockey_reference |>
  filter(season >= 2019, gp >= 20) |>
  select(
    Player = player,
    Age = age,
    Team = tm,
    Pos = pos,
    Season = season,
    GP = gp,
    G = g,
    A = a,
    Pts = pts,
    `+/-` = x,
    SOG = s,
    `S%` = s_percent,
    `CF%` = cf_percent,
    `FF%` = ff_percent,
    PDO = pdo,
    AvgTOI = atoi
  ) |>
  arrange(Season, desc(Pts))

# 6. DraftKings showdown — Edmonton vs Colorado (2022 playoffs)
dk_edm_col_clean <- dk_edm_col |>
  select(
    Player = name,
    Pos = position,
    Team = team_abbrev,
    `Roster Slot` = roster_position,
    Salary = salary,
    `Avg DK Pts` = avg_points_per_game,
    Game = game_info
  ) |>
  arrange(desc(Salary))

# Named list for UI selector — each entry has display info and the data
datasets_meta <- list(
  list(
    key = "nhl_teams_22",
    name = "NHL Team Stats 2022-23",
    emoji = "🏒",
    level = "Beginner",
    pkg = "ISAR",
    rows = nrow(nhl_teams_clean),
    cols_n = ncol(nhl_teams_clean),
    data = nhl_teams_clean,
    desc = paste0(
      "Season-level statistics for all 32 NHL teams in 2022-23. ",
      "Includes wins, losses, goals for/against, power play %, penalty kill %, ",
      "shots per game, save %, and shooting %. Perfect for beginner exercises — ",
      "every row is one team and the numbers are easy to interpret."
    ),
    col_glossary = list(
      list(col = "Team", def = "Team full name"),
      list(col = "GP", def = "Games played"),
      list(
        col = "W / L / OT",
        def = "Wins, regulation losses, overtime/shootout losses"
      ),
      list(
        col = "Pts",
        def = "Points in the standings (2 for a win, 1 for an OT loss)"
      ),
      list(col = "Pts%", def = "Points earned out of maximum possible (%)"),
      list(col = "GF/GP", def = "Goals scored per game (offensive output)"),
      list(col = "GA/GP", def = "Goals allowed per game (defensive output)"),
      list(
        col = "PP%",
        def = "Power play conversion rate: goals ÷ opportunities"
      ),
      list(col = "PK%", def = "Penalty kill success rate"),
      list(col = "S/GP", def = "Shots on goal per game"),
      list(col = "SV%", def = "Goalie save percentage"),
      list(col = "S%", def = "Team shooting percentage: goals ÷ shots")
    ),
    exercises = list(
      list(
        phase = "Phase 1",
        book = "Hands-On Programming with R",
        title = "Indexing and subsetting",
        desc = "Practice Ch 4–7 indexing skills on real team data.",
        code = 'library(ISAR)\ndata("nhl_team_stats_2022")\n\n# Which teams scored more than 3.5 goals per game?\nnhl_team_stats_2022[nhl_team_stats_2022$stat_goals_per_game > 3.5, "team_name"]'
      ),
      list(
        phase = "Phase 2",
        book = "R for Data Science (2e)",
        title = "dplyr basics: filter, arrange, select",
        desc = "Apply Ch 3–5 verbs to find the best and worst teams.",
        code = 'library(dplyr)\nlibrary(ISAR)\ndata("nhl_team_stats_2022")\n\nnhl_team_stats_2022 |>\n  select(team_name, stat_pts, stat_goals_per_game, stat_goals_against_per_game) |>\n  arrange(desc(stat_pts)) |>\n  head(10)'
      ),
      list(
        phase = "Phase 3",
        book = "R Graphics Cookbook (2e)",
        title = "Scatter plot: offense vs defense",
        desc = "Ch 4–5 recipe: scatter plot with team labels.",
        code = 'library(ggplot2)\nlibrary(ISAR)\ndata("nhl_team_stats_2022")\n\nggplot(nhl_team_stats_2022,\n       aes(x = stat_goals_per_game, y = stat_goals_against_per_game)) +\n  geom_point() +\n  geom_text(aes(label = team_name), size = 2.5, vjust = -0.5) +\n  labs(x = "Goals for per game", y = "Goals against per game",\n       title = "NHL Team Offense vs Defense, 2022-23")'
      ),
      list(
        phase = "Phase 5",
        book = "ModernDive / ISLR",
        title = "Linear regression: does PP% predict wins?",
        desc = "Fit a simple linear model — the entry point for regression in sport analytics.",
        code = 'library(ISAR)\ndata("nhl_team_stats_2022")\n\nmodel <- lm(stat_wins ~ stat_power_play_percentage, data = nhl_team_stats_2022)\nsummary(model)'
      )
    )
  ),

  list(
    key = "avs_skaters",
    name = "Colorado Avalanche Skaters 2022-23",
    emoji = "⛸️",
    level = "Beginner",
    pkg = "ISAR",
    rows = nrow(avs_skaters),
    cols_n = ncol(avs_skaters),
    data = avs_skaters,
    desc = paste0(
      "Individual skater statistics for the Colorado Avalanche's 2022-23 season — ",
      "the same team that won the Stanley Cup the year before. ",
      "23 players, clean one-row-per-player format, ideal for sorting, filtering, ",
      "and plotting player performance. Nathan MacKinnon, Cale Makar, ",
      "and Mikko Rantanen are in here."
    ),
    col_glossary = list(
      list(col = "Player", def = "Player full name"),
      list(col = "#", def = "Jersey number"),
      list(
        col = "Pos",
        def = "Position: C (center), LW/RW (wing), D (defenseman)"
      ),
      list(col = "GP", def = "Games played"),
      list(col = "G / A", def = "Goals and assists"),
      list(col = "Pts", def = "Total points (G + A)"),
      list(
        col = "+/-",
        def = "Plus-minus: on-ice goal differential at even strength"
      ),
      list(col = "SOG", def = "Shots on goal"),
      list(col = "S%", def = "Shooting percentage: G ÷ SOG × 100"),
      list(col = "Hits", def = "Body checks delivered"),
      list(col = "Blk", def = "Shots blocked"),
      list(col = "PPG/PPP", def = "Power play goals / power play points"),
      list(col = "TOI", def = "Total time on ice (seconds)")
    ),
    exercises = list(
      list(
        phase = "Phase 1",
        book = "Hands-On Programming with R",
        title = "Explore objects and data frames",
        desc = "Use HOPR Ch 4–7 skills: inspect structure, pull a column, find the max.",
        code = 'library(ISAR)\ndata("avs_roster_2022")\ndata("avs_stats_2022")\n\n# Explore the roster\nstr(avs_roster_2022)\n\n# How many players are at each position?\ntable(avs_roster_2022$position_abbreviation)'
      ),
      list(
        phase = "Phase 2",
        book = "R for Data Science (2e)",
        title = "Join roster and stats (Ch 19 — joins)",
        desc = "The canonical R4DS joins exercise with hockey data.",
        code = 'library(dplyr)\nlibrary(ISAR)\ndata("avs_roster_2022")\ndata("avs_stats_2022")\n\navs_2023 <- avs_roster_2022 |>\n  inner_join(\n    avs_stats_2022 |> filter(season_start == 2022),\n    by = "person_id"\n  ) |>\n  filter(position_abbreviation != "G") |>\n  select(person_full_name, position_abbreviation,\n         stat_goals, stat_assists, stat_points) |>\n  arrange(desc(stat_points))\n\nhead(avs_2023, 10)'
      ),
      list(
        phase = "Phase 2",
        book = "R for Data Science (2e)",
        title = "Group summaries by position (Ch 3)",
        desc = "Summarise goals and points by position — the group_by + summarise pattern.",
        code = 'library(dplyr)\n\n# Assumes avs_skaters is loaded\navs_skaters |>\n  group_by(Pos) |>\n  summarise(\n    n_players   = n(),\n    avg_goals   = mean(G),\n    avg_points  = mean(Pts),\n    avg_plus_minus = mean(`+/-`)\n  ) |>\n  arrange(desc(avg_points))'
      ),
      list(
        phase = "Phase 3",
        book = "R Graphics Cookbook (2e)",
        title = "Bar chart: top scorers",
        desc = "Ch 2–3 recipe: horizontal bar chart of player points.",
        code = 'library(ggplot2)\n\n# Assumes avs_skaters is loaded\navs_skaters |>\n  slice_max(Pts, n = 10) |>\n  ggplot(aes(x = Pts, y = reorder(Player, Pts))) +\n  geom_col() +\n  labs(x = "Points", y = NULL,\n       title = "Colorado Avalanche: Top 10 Scorers, 2022-23")'
      )
    )
  ),

  list(
    key = "avs_goalies",
    name = "Colorado Avalanche Goalies 2022-23",
    emoji = "🥅",
    level = "Beginner",
    pkg = "ISAR",
    rows = nrow(avs_goalies),
    cols_n = ncol(avs_goalies),
    data = avs_goalies,
    desc = paste0(
      "Goalie statistics for Alexandar Georgiev and Pavel Francouz, the two ",
      "Avalanche goalies in 2022-23. Small dataset (2 rows) — perfect for ",
      "a first comparison exercise and for understanding the difference between ",
      "GAA (goals against average) and SV% (save percentage)."
    ),
    col_glossary = list(
      list(col = "Player", def = "Goalie name"),
      list(col = "GP", def = "Games played"),
      list(
        col = "W / L / OT",
        def = "Wins, regulation losses, overtime losses"
      ),
      list(col = "GAA", def = "Goals against average per 60 minutes"),
      list(
        col = "SV%",
        def = "Save percentage: saves ÷ shots faced. Higher is better. Elite: >0.915"
      ),
      list(col = "SO", def = "Shutouts"),
      list(col = "SA", def = "Shots against (total shots the goalie faced)"),
      list(col = "GA", def = "Goals against"),
      list(col = "Saves", def = "Shots saved (SA − GA)")
    ),
    exercises = list(
      list(
        phase = "Phase 1",
        book = "Hands-On Programming with R",
        title = "Compute a new stat with arithmetic",
        desc = "HOPR Ch 2: use R as a calculator to verify save percentage.",
        code = '# SV% = Saves / Shots Against\n# Verify by hand for Georgiev\ngeorgiev_saves <- 1594\ngeorgiev_sa    <- 1744\ngeorgiev_saves / georgiev_sa  # should match the SV% column'
      ),
      list(
        phase = "Phase 2",
        book = "R for Data Science (2e)",
        title = "Compute GAA from raw data (mutate, Ch 3)",
        desc = "Use mutate() to add a calculated column: GA per 60 minutes.",
        code = 'library(dplyr)\nlibrary(ISAR)\ndata("avs_stats_2022")\n\navs_stats_2022 |>\n  filter(season_start == 2022, !is.na(stat_wins)) |>\n  select(person_id, stat_wins, stat_goals_against,\n         stat_shots_against, stat_save_percentage) |>\n  mutate(sv_pct_check = round(1 - stat_goals_against / stat_shots_against, 3))'
      )
    )
  ),

  list(
    key = "nhl_skaters_multi",
    name = "NHL Skaters 2019–2023 (Multi-season)",
    emoji = "📈",
    level = "Intermediate",
    pkg = "ISAR",
    rows = nrow(nhl_skaters_multi),
    cols_n = ncol(nhl_skaters_multi),
    data = nhl_skaters_multi,
    desc = paste0(
      "Skater statistics from Hockey Reference across 5 seasons (2019–2023), ",
      "covering 3,731 player-seasons for players with at least 20 GP. ",
      "Includes traditional stats (G, A, Pts) alongside advanced metrics: ",
      "Corsi For % (CF%), Fenwick For % (FF%), and PDO. ",
      "Great for trend analysis across seasons and for learning about ",
      "possession-based analytics."
    ),
    col_glossary = list(
      list(
        col = "Player / Team / Season",
        def = "Player name, team abbreviation, and season end year (e.g. 2023 = 2022-23)"
      ),
      list(
        col = "GP / G / A / Pts",
        def = "Games played, goals, assists, points"
      ),
      list(col = "+/-", def = "Even-strength goal differential while on ice"),
      list(col = "SOG", def = "Shots on goal"),
      list(col = "S%", def = "Shooting percentage"),
      list(
        col = "CF%",
        def = "Corsi For %: percentage of all shot attempts (on goal, missed, blocked) taken by the player's team while they were on ice. >50% means the team controlled the puck more. A possession metric."
      ),
      list(
        col = "FF%",
        def = "Fenwick For %: like CF% but excludes blocked shots. Considered a slightly cleaner possession proxy."
      ),
      list(
        col = "PDO",
        def = "Team shooting% + goalie SV% while player was on ice × 100. Values near 100 are 'neutral'; much above/below may indicate luck."
      ),
      list(col = "AvgTOI", def = "Average time on ice per game (MM:SS)")
    ),
    exercises = list(
      list(
        phase = "Phase 2",
        book = "R for Data Science (2e)",
        title = "Filter + arrange: best single seasons",
        desc = "Combine filter(), arrange(), and slice_max() from R4DS Ch 3.",
        code = 'library(dplyr)\nlibrary(ISAR)\ndata("nhl_data_hockey_reference")\n\n# Top 10 point seasons from 2019-2023\nnhl_data_hockey_reference |>\n  filter(season >= 2019, gp >= 60) |>\n  select(player, tm, pos, season, gp, g, a, pts) |>\n  slice_max(pts, n = 10)'
      ),
      list(
        phase = "Phase 2",
        book = "R for Data Science (2e)",
        title = "Trend analysis: points over seasons (group_by + summarise)",
        desc = "Compute average league-wide scoring by season — shows the 'scoring era'.",
        code = 'library(dplyr)\nlibrary(ISAR)\ndata("nhl_data_hockey_reference")\n\nnhl_data_hockey_reference |>\n  filter(season >= 2019, gp >= 60) |>\n  group_by(season) |>\n  summarise(\n    n_players      = n(),\n    avg_pts        = mean(pts, na.rm = TRUE),\n    avg_goals      = mean(g, na.rm = TRUE),\n    median_cf_pct  = median(cf_percent, na.rm = TRUE)\n  )'
      ),
      list(
        phase = "Phase 3",
        book = "Fundamentals of Data Visualization",
        title = "Scatter: goals vs Corsi (possession vs production)",
        desc = "Do players who control puck possession score more? A classic hockey analytics question.",
        code = 'library(ggplot2)\nlibrary(dplyr)\nlibrary(ISAR)\ndata("nhl_data_hockey_reference")\n\nnhl_data_hockey_reference |>\n  filter(season == 2023, gp >= 50, pos != "G") |>\n  ggplot(aes(x = cf_percent, y = pts)) +\n  geom_point(alpha = 0.5) +\n  geom_smooth(method = "lm", se = FALSE) +\n  labs(x = "Corsi For % (CF%)",\n       y = "Points",\n       title = "Possession vs Production: NHL Skaters 2022-23")'
      ),
      list(
        phase = "Phase 5",
        book = "Introduction to Statistical Learning (ISLR)",
        title = "Regression: predict points from shots and CF%",
        desc = "Fit a multiple linear regression — Ch 3 of ISLR in action on hockey data.",
        code = 'library(dplyr)\nlibrary(ISAR)\ndata("nhl_data_hockey_reference")\n\nskaters <- nhl_data_hockey_reference |>\n  filter(season == 2023, gp >= 50, !pos %in% c("G", "D"))\n\nmodel <- lm(pts ~ s + cf_percent + pdo, data = skaters)\nsummary(model)'
      )
    )
  ),

  list(
    key = "dk_edm_col",
    name = "DraftKings: Edmonton vs Colorado (Playoff)",
    emoji = "💰",
    level = "Intermediate",
    pkg = "ISAR",
    rows = nrow(dk_edm_col_clean),
    cols_n = ncol(dk_edm_col_clean),
    data = dk_edm_col_clean,
    desc = paste0(
      "DraftKings daily fantasy salary data for the 2022 Stanley Cup Playoff game ",
      "between the Edmonton Oilers and Colorado Avalanche (May 31, 2022). ",
      "Each row is a player's DK roster slot with their salary and average fantasy ",
      "points per game. Useful for sorting, filtering, and optimization exercises. ",
      "Connor McDavid and Nathan MacKinnon are both in here at the top salary tier."
    ),
    col_glossary = list(
      list(col = "Player", def = "Player name"),
      list(
        col = "Pos",
        def = "C (center), LW/RW (wings), D (defenseman), G (goalie)"
      ),
      list(
        col = "Team",
        def = "Team abbreviation (EDM = Edmonton, COL = Colorado)"
      ),
      list(
        col = "Roster Slot",
        def = "CPT = Captain slot (1.5× points multiplier), FLEX = regular slot"
      ),
      list(
        col = "Salary",
        def = "DraftKings salary in dollars. Total roster salary cap: $50,000"
      ),
      list(
        col = "Avg DK Pts",
        def = "Average DraftKings fantasy points per game (season average)"
      ),
      list(col = "Game", def = "Game matchup and time")
    ),
    exercises = list(
      list(
        phase = "Phase 1",
        book = "Hands-On Programming with R",
        title = "Sort and filter salary data",
        desc = "Practice HOPR Ch 4–7: pull the top-salary players and filter by team.",
        code = 'library(ISAR)\ndata("dk_edm_col")\n\n# Top 5 most expensive players\ndk_edm_col[order(dk_edm_col$salary, decreasing = TRUE), ][1:5, ]\n\n# Filter to Edmonton players only\ndk_edm_col[dk_edm_col$team_abbrev == "EDM", ]'
      ),
      list(
        phase = "Phase 2",
        book = "R for Data Science (2e)",
        title = "Value analysis: points per dollar",
        desc = "Use mutate() and arrange() to find the best 'value' players in DFS.",
        code = 'library(dplyr)\nlibrary(ISAR)\ndata("dk_edm_col")\n\ndk_edm_col |>\n  filter(roster_position == "FLEX") |>  # regular slots only\n  mutate(pts_per_k = avg_points_per_game / (salary / 1000)) |>\n  select(name, team_abbrev, position, salary, avg_points_per_game, pts_per_k) |>\n  arrange(desc(pts_per_k))'
      ),
      list(
        phase = "Phase 4",
        book = "Introduction to Sports Analytics using R",
        title = "DraftKings showdown optimization (ISAR Ch on DFS)",
        desc = "Follow the ISAR textbook chapter on DFS lineup construction with this exact dataset.",
        code = '# This dataset is the exact one used in the ISAR textbook.\n# Follow along with the DraftKings Showdown chapter.\nlibrary(ISAR)\ndata("dk_edm_col")\n\n# Total number of players available\nnrow(dk_edm_col)\n\n# Salary distribution by position\ntapply(dk_edm_col$salary, dk_edm_col$position, mean)'
      )
    )
  )
)

# Build names vector for radioButtons
dataset_names <- setNames(
  seq_along(datasets_meta),
  sapply(datasets_meta, function(d) paste(d$emoji, d$name))
)

# ── Resource data ─────────────────────────────────────────────────────────────

resources <- list(
  list(
    phase = "Phase 1",
    phase_id = "p1",
    title = "Getting started",
    sub = "Months 1–2",
    color = "#085041",
    bg = "#E1F5EE",
    books = list(
      list(
        title = "Hands-On Programming with R",
        url = "https://rstudio-education.github.io/hopr/",
        use = "all",
        featured = TRUE,
        verdict = "Read every page. The single best first book for someone with zero coding experience.",
        desc = "Built for non-programmers, teaching you how to think like a programmer through fun projects — dice, cards, slot machines — rather than dry syntax. By the end you'll understand objects, functions, loops, and how R actually works.",
        sections = list(
          list(
            y = TRUE,
            t = "Part 1 (Ch 1–3): R basics, console, packages, help pages — all essential"
          ),
          list(
            y = TRUE,
            t = "Part 2 (Ch 4–7): R objects, data frames, indexing — critical for sport data"
          ),
          list(
            y = TRUE,
            t = "Part 3 (Ch 8–12): environments, loops, S3 objects — read it, don't stress if it's slow to click"
          )
        ),
        sport = "When you finish this book, replace the example datasets with a sport CSV — hockey box scores, game results — and redo the same exercises."
      ),
      list(
        title = "fasteR: Fast Lane to Learning R",
        url = "https://github.com/matloff/faster#less6",
        use = "parts",
        featured = FALSE,
        verdict = "Use as a companion practice tool alongside HOPR, not as a replacement for it.",
        desc = "Short and console-focused — good for drilling the basics without reading a full chapter.",
        sections = list(
          list(
            y = TRUE,
            t = "Lessons 1–10: vectors, data frames, table(), tapply() — use for extra practice"
          ),
          list(
            y = TRUE,
            t = "Lessons 11–18: plotting basics, lm() intro — worth reading through"
          ),
          list(
            y = FALSE,
            t = "Lessons 19+: more advanced base R; skip until Phase 2 is done"
          )
        ),
        sport = "Grab a hockey CSV and run through the early lessons using your own data instead of the built-in examples."
      ),
      list(
        title = "R for Graduate Students",
        url = "https://bookdown.org/yih_huynh/Guide-to-R-Book/",
        use = "parts",
        featured = FALSE,
        verdict = "Optional safety net — use it if HOPR ever feels too fast, not alongside it.",
        desc = "Very gentle pacing written for grad students who have never coded. If HOPR feels overwhelming at any point, this is the backup.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1–6: R setup, basics, data types, data frames — supplementary reading only"
          ),
          list(
            y = TRUE,
            t = "Ch 7–10: visualization and data manipulation basics"
          ),
          list(
            y = FALSE,
            t = "Ch 11+: statistics sections — covered better by ModernDive in Phase 4"
          )
        ),
        sport = NULL
      ),
      list(
        title = "An Introduction to R",
        url = "https://intro2r.com",
        use = "parts",
        featured = FALSE,
        verdict = "Bookmark it as a reference. Don't read it linearly.",
        desc = "Comprehensive but dry. Better for looking up specific questions than reading cover-to-cover.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1–3: installing R and RStudio, basic setup — useful early on"
          ),
          list(y = FALSE, t = "Ch 4–9: covered better in HOPR and R4DS"),
          list(
            y = FALSE,
            t = "Statistics chapters — covered better later by ModernDive"
          )
        ),
        sport = NULL
      )
    )
  ),
  list(
    phase = "Phase 2",
    phase_id = "p2",
    title = "Core R & the tidyverse",
    sub = "Months 2–5 · the most important phase",
    color = "#3C3489",
    bg = "#EEEDFE",
    books = list(
      list(
        title = "R for Data Science (2e)",
        url = "https://r4ds.hadley.nz",
        use = "most",
        featured = TRUE,
        verdict = "The most important book on this entire list. Read nearly all of it.",
        desc = "This is where you go from 'I can write R code' to 'I can actually do data analysis.' The tidyverse is the lingua franca of R analytics, and this book teaches it better than anything else.",
        sections = list(
          list(
            y = TRUE,
            t = "Whole Game (Ch 1–8): read every word — this is your foundation"
          ),
          list(
            y = TRUE,
            t = "Visualize (Ch 9–11): ggplot2 layers, EDA, chart communication — essential"
          ),
          list(
            y = TRUE,
            t = "Transform (Ch 12–19): strings, factors, dates, joins — all critical for sport data"
          ),
          list(y = TRUE, t = "Program (Ch 25–26): functions and iteration"),
          list(y = TRUE, t = "Communicate (Ch 28–29): Quarto chapters"),
          list(
            y = FALSE,
            t = "Import Ch 22–23 (Arrow, hierarchical data): can wait"
          ),
          list(
            y = FALSE,
            t = "Ch 27 (base R field guide): come back after 6 months"
          )
        ),
        sport = "The joins chapter (Ch 19) is especially important — sport data almost always lives across multiple tables (players, teams, games, stats) that need combining."
      ),
      list(
        title = "R Programming for Data Science",
        url = "https://bookdown.org/rdpeng/rprogdatascience/",
        use = "parts",
        featured = FALSE,
        verdict = "Selected chapters only — fills conceptual gaps that R4DS doesn't cover.",
        desc = "Goes deeper on how R works under the hood. A few chapters will prevent a lot of future frustration.",
        sections = list(
          list(y = TRUE, t = "Ch 4–6: R nuts and bolts, getting data in/out"),
          list(y = TRUE, t = "Ch 13: debugging and profiling"),
          list(
            y = TRUE,
            t = "Ch 14: vectorized operations — short and important"
          ),
          list(
            y = FALSE,
            t = "Ch 7–12 and 15+: overlaps with HOPR or not needed yet"
          )
        ),
        sport = NULL
      ),
      list(
        title = "R Cookbook (2e)",
        url = "https://rc2e.com",
        use = "parts",
        featured = FALSE,
        verdict = "Keep it bookmarked and search it constantly — don't read it linearly.",
        desc = "Structured as Q&A: 'how do I do X in R?' Invaluable when working on real sport data.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1–5: basics, navigating R, data structures, I/O — scan these early"
          ),
          list(
            y = TRUE,
            t = "Ch 6 (data transformation) and Ch 10 (graphics): return here when stuck"
          ),
          list(
            y = FALSE,
            t = "Statistics chapters: use for R syntax lookup only, not stat concepts"
          )
        ),
        sport = NULL
      ),
      list(
        title = "Tidyverse Style Guide",
        url = "https://style.tidyverse.org",
        use = "parts",
        featured = FALSE,
        verdict = "Read the first half once, keep as a reference.",
        desc = "Writing clean, readable code matters — especially when sharing work with a team or in a portfolio.",
        sections = list(
          list(
            y = TRUE,
            t = "Files, syntax, functions sections — read once after Phase 1"
          ),
          list(
            y = FALSE,
            t = "Pipes and ggplot2 sections: read when you get there in R4DS"
          )
        ),
        sport = NULL
      )
    )
  ),
  list(
    phase = "Phase 3",
    phase_id = "p3",
    title = "Visualization",
    sub = "Parallel with Phase 2",
    color = "#633806",
    bg = "#FAEEDA",
    books = list(
      list(
        title = "R Graphics Cookbook (2e)",
        url = "https://r-graphics.org",
        use = "parts",
        featured = TRUE,
        verdict = "The most practical visualization book. Use it like a recipe book.",
        desc = "When you know the chart you want but can't remember the ggplot2 code, this is where you go. Scatter plots, bar charts, line charts — all covered with copy-paste code.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 2–3: bar charts and lines — most common sport analytics charts"
          ),
          list(
            y = TRUE,
            t = "Ch 4–5: scatter plots and line graphs — essential for performance data"
          ),
          list(
            y = TRUE,
            t = "Ch 8: axes, scales, legends — you'll need this constantly"
          ),
          list(
            y = TRUE,
            t = "Ch 10–11: custom themes, colors — makes charts look professional"
          ),
          list(
            y = FALSE,
            t = "Ch 13–15 (3D, maps, network graphs): save for later"
          )
        ),
        sport = "Scatter plots (player efficiency), bar charts (team stats), line charts (player development over a season) — this book covers all of them."
      ),
      list(
        title = "Fundamentals of Data Visualization",
        url = "https://clauswilke.com/dataviz/",
        use = "parts",
        featured = FALSE,
        verdict = "Read the conceptual chapters — no R code, but essential design thinking.",
        desc = "About WHY certain charts work and others don't. Valuable for sport analytics where you're often presenting to coaches or front offices.",
        sections = list(
          list(
            y = TRUE,
            t = "Part I (Ch 2–9): mapping data, coordinate systems, color — essential design thinking"
          ),
          list(
            y = TRUE,
            t = "Ch 17–19: proportional ink, overlapping points — directly applicable to shot charts"
          ),
          list(y = FALSE, t = "Part III and technical notes: save for later")
        ),
        sport = NULL
      ),
      list(
        title = "Data Visualization (Healy)",
        url = "https://socviz.co",
        use = "parts",
        featured = FALSE,
        verdict = "Read Ch 1 and dip into examples — the craft advice is universally useful.",
        desc = "Great for learning how to make charts tell a story, which is exactly what sport analytics presentations need.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1: look at data — a must-read on how to think about visualization"
          ),
          list(
            y = TRUE,
            t = "Ch 3–5: ggplot2 basics, refining plots — practical and sport-applicable"
          ),
          list(
            y = FALSE,
            t = "Ch 7–8: maps and specialized graphs — skip for now"
          )
        ),
        sport = NULL
      ),
      list(
        title = "ggplot2 (3e)",
        url = "https://ggplot2-book.org",
        use = "later",
        featured = FALSE,
        verdict = "Save for later — after R4DS and the Graphics Cookbook.",
        desc = "The definitive deep reference on ggplot2, written by the package author. Goes far deeper than a beginner needs.",
        sections = list(
          list(
            y = FALSE,
            t = "Save until after completing R4DS and practicing for several months"
          ),
          list(
            y = TRUE,
            t = "When you do read it: Part I and Part II (layers) are most useful for sport analytics"
          )
        ),
        sport = NULL
      )
    )
  ),
  list(
    phase = "Phase 4",
    phase_id = "p4",
    title = "Sport analytics applied",
    sub = "Months 4–8 · the sport-specific bridge",
    color = "#0C447C",
    bg = "#E6F1FB",
    books = list(
      list(
        title = "Introduction to Sports Analytics using R",
        url = "https://www.prospectpressvt.com/textbooks/elmore-sports-analytics",
        use = "all",
        featured = TRUE,
        verdict = "Read all of it. The only book on this list built specifically for sport analytics in R.",
        desc = "Elmore & Urbaczewski (2024) — covers data acquisition, web scraping, regression, prediction, simulation, visualization, and cluster models. Sports covered include basketball, football, ice hockey, soccer, golf. Companion ISAR R package includes real datasets.",
        sections = list(
          list(
            y = TRUE,
            t = "All chapters — this book is the direct application of Phases 1–2 to sport data"
          ),
          list(
            y = TRUE,
            t = "Regression and prediction chapters: the analytical core of sport analytics"
          ),
          list(
            y = TRUE,
            t = "Cluster models chapter: powerful for player archetype and position analysis"
          ),
          list(
            y = TRUE,
            t = "Web scraping and data acquisition: essential for building your own datasets"
          )
        ),
        sport = "Install the ISAR package (install.packages('ISAR')) to access the real datasets used throughout the book — including ice hockey data."
      )
    )
  ),
  list(
    phase = "Phase 5",
    phase_id = "p5",
    title = "Statistics & machine learning",
    sub = "Months 6–12+",
    color = "#993C1D",
    bg = "#FAECE7",
    books = list(
      list(
        title = "Statistical Inference via Data Science (ModernDive)",
        url = "https://moderndive.com",
        use = "all",
        featured = TRUE,
        verdict = "Read all of it. The perfect bridge from R4DS to statistics.",
        desc = "Written for people who know how to use R but don't yet know statistics. Covers regression, hypothesis testing, and bootstrapping using tidyverse tools.",
        sections = list(
          list(
            y = TRUE,
            t = "All chapters — not long, and every part is relevant to sport analytics"
          )
        ),
        sport = "Regression is the backbone of sport analytics: predicting outcomes, player valuation, identifying factors that drive winning."
      ),
      list(
        title = "Introduction to Statistical Learning (ISLR)",
        url = "https://www.statlearning.com",
        use = "parts",
        featured = FALSE,
        verdict = "Selected chapters — where sport analytics gets serious.",
        desc = "The canonical ML textbook. Several chapters are directly essential for predicting match outcomes, classifying player types, and clustering similar players.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1–3: introduction and linear regression — read carefully"
          ),
          list(
            y = TRUE,
            t = "Ch 4: classification (logistic regression) — key for predicting win/loss"
          ),
          list(
            y = TRUE,
            t = "Ch 5: resampling (cross-validation, bootstrap) — essential for model evaluation"
          ),
          list(
            y = TRUE,
            t = "Ch 8: tree-based methods, random forests — widely used in sport analytics"
          ),
          list(
            y = TRUE,
            t = "Ch 12: unsupervised learning, clustering — great for player archetype analysis"
          ),
          list(
            y = FALSE,
            t = "Ch 6, 7, 9: regularization, non-linear, SVMs — optional"
          ),
          list(y = FALSE, t = "Ch 10–11 (deep learning): save for much later")
        ),
        sport = "Clustering (Ch 12) is particularly powerful: grouping players by playing style, identifying positional archetypes, finding comparable historical players."
      ),
      list(
        title = "Tidy Modeling with R",
        url = "https://www.tmwr.org",
        use = "parts",
        featured = FALSE,
        verdict = "Read after ISLR — this is how you implement ML in R properly.",
        desc = "Where ISLR teaches the concepts, tidymodels teaches the framework for building and evaluating models in a clean, reproducible workflow.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1–9: tidymodels fundamentals, recipes, workflows — read carefully"
          ),
          list(
            y = TRUE,
            t = "Ch 10–12: resampling, comparing models — important for sport model evaluation"
          ),
          list(
            y = FALSE,
            t = "Ch 13–20: advanced feature engineering, ensembles — save for later"
          )
        ),
        sport = NULL
      ),
      list(
        title = "Forecasting: Principles & Practice",
        url = "https://otexts.com/fpp3/",
        use = "parts",
        featured = FALSE,
        verdict = "Selected chapters — time series is critical for sport analytics.",
        desc = "Sport analytics is full of time series: player performance over a career, team momentum over a season, fatigue effects over a schedule.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1–5: time series basics, decomposition, simple forecasting"
          ),
          list(
            y = TRUE,
            t = "Ch 8: ARIMA models — useful for player and team trend analysis"
          ),
          list(y = FALSE, t = "Ch 9–12: more advanced models — optional")
        ),
        sport = "Season-long trend analysis, hot streaks, fatigue patterns — all time series problems."
      ),
      list(
        title = "Hands-on Machine Learning with R",
        url = "https://bradleyboehmke.github.io/HOML/",
        use = "parts",
        featured = FALSE,
        verdict = "Read alongside ISLR — better R code examples, same concepts.",
        desc = "Where ISLR is theory-forward, this is practice-forward with better implementation examples.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 2, 4, 5: modeling process, linear and logistic regression — start here"
          ),
          list(
            y = TRUE,
            t = "Ch 9–10: random forests, gradient boosting — most useful ML for sport"
          ),
          list(y = FALSE, t = "Deep learning chapters: skip for now")
        ),
        sport = NULL
      ),
      list(
        title = "Causal Inference in R",
        url = "https://www.r-causal.org",
        use = "later",
        featured = FALSE,
        verdict = "Save for 12–18 months in — important but needs statistical foundations first.",
        desc = "The most interesting sport analytics questions are causal: does this player cause their team to win? Does this training intervention actually improve performance?",
        sections = list(),
        sport = "Increasingly used in serious sport analytics orgs. Earmark for Year 2."
      )
    )
  ),
  list(
    phase = "Phase 6",
    phase_id = "p6",
    title = "Shiny & Quarto output",
    sub = "Start whenever curious — months 5–10",
    color = "#085041",
    bg = "#E1F5EE",
    books = list(
      list(
        title = "Mastering Shiny (2e)",
        url = "https://mastering-shiny.org",
        use = "parts",
        featured = TRUE,
        verdict = "Start after Phase 2 is complete — Shiny dashboards are a major sport analytics output.",
        desc = "Interactive dashboards are how sport analysts communicate with front offices and coaching staffs who don't run R themselves.",
        sections = list(
          list(
            y = TRUE,
            t = "Ch 1–5: your first app, basic UI, reactive programming — read carefully"
          ),
          list(
            y = TRUE,
            t = "Ch 6–8: layouts, graphics in Shiny, user feedback — practical"
          ),
          list(
            y = FALSE,
            t = "Ch 9–14: modules, testing, performance — save for bigger apps"
          ),
          list(y = FALSE, t = "Ch 15+: advanced patterns — much later")
        ),
        sport = "A Shiny dashboard showing shot charts, player comparison sliders, or live game data is exactly the kind of deliverable that gets noticed in sport analytics roles."
      ),
      list(
        title = "Quarto (quarto.org)",
        url = "https://quarto.org",
        use = "parts",
        featured = FALSE,
        verdict = "Learn the basics early — Quarto is how sport analysts share their work.",
        desc = "Every sport analytics report and presentation you produce should be a Quarto document. Reproducible, professional, shareable.",
        sections = list(
          list(
            y = TRUE,
            t = "Get started guide and HTML documents section — read these first"
          ),
          list(
            y = TRUE,
            t = "Presentations (revealjs) — great for sharing analysis with coaching staff"
          ),
          list(
            y = FALSE,
            t = "Websites, books, manuscripts: save for when you need them"
          )
        ),
        sport = "Being able to hand a coach a polished, reproducible HTML report of player analysis is a real professional differentiator."
      ),
      list(
        title = "Engineering Production-Grade Shiny",
        url = "https://engineering-shiny.org",
        use = "later",
        featured = FALSE,
        verdict = "Save for when building serious deployed Shiny apps.",
        desc = "The golem framework, testing, deployment, modules — professional Shiny engineering.",
        sections = list(),
        sport = NULL
      )
    )
  )
)

# Flatten resources for progress tracker
all_books <- do.call(
  rbind,
  lapply(resources, function(ph) {
    do.call(
      rbind,
      lapply(ph$books, function(b) {
        data.frame(
          phase = ph$phase,
          phase_id = ph$phase_id,
          phase_title = ph$title,
          title = b$title,
          url = b$url,
          use = b$use,
          featured = b$featured,
          verdict = b$verdict,
          stringsAsFactors = FALSE
        )
      })
    )
  })
)

# ── Badge helpers ─────────────────────────────────────────────────────────────

badge_html <- function(use) {
  cfg <- list(
    all = list(bg = "#E1F5EE", color = "#085041", label = "Read all"),
    most = list(bg = "#EEEDFE", color = "#3C3489", label = "Read most"),
    parts = list(bg = "#FAEEDA", color = "#633806", label = "Selected parts"),
    later = list(bg = "#F1EFE8", color = "#5F5E5A", label = "Save for later"),
    skip = list(bg = "#FCEBEB", color = "#A32D2D", label = "Not needed")
  )
  cfg <- cfg[[use]] %||% cfg[["parts"]]
  tags$span(
    cfg$label,
    style = paste0(
      "background:",
      cfg$bg,
      ";color:",
      cfg$color,
      ";",
      "font-size:11px;font-weight:500;padding:2px 8px;border-radius:20px;",
      "white-space:nowrap;display:inline-block;"
    )
  )
}

level_badge <- function(lvl) {
  cfg <- list(
    "Beginner" = list(bg = "#E1F5EE", color = "#085041"),
    "Intermediate" = list(bg = "#EEEDFE", color = "#3C3489")
  )
  c <- cfg[[lvl]] %||% list(bg = "#F1EFE8", color = "#5F5E5A")
  tags$span(
    lvl,
    style = paste0(
      "background:",
      c$bg,
      ";color:",
      c$color,
      ";",
      "font-size:11px;font-weight:500;padding:2px 8px;border-radius:20px;",
      "display:inline-block;"
    )
  )
}

phase_badge_html <- function(ph_label, bg, color) {
  tags$span(
    ph_label,
    style = paste0(
      "background:",
      bg,
      ";color:",
      color,
      ";",
      "font-size:11px;font-weight:600;padding:2px 8px;",
      "border-radius:20px;display:inline-block;margin-right:4px;"
    )
  )
}

# ── UI ────────────────────────────────────────────────────────────────────────

ui <- page_navbar(
  title = tags$span(
    bs_icon("person-arms-up"),
    " ",
    tags$strong("Hockey R Learning Hub")
  ),
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#1a6fa8",
    success = "#1D9E75",
    font_scale = 0.95
  ),
  bg = "#1a6fa8",
  window_title = "Hockey R Learning Hub",
  header = tags$style(HTML(
    "
    .navbar-nav .nav-link,
    .navbar-nav .nav-link.active,
    .navbar-nav .nav-link:focus,
    .navbar-nav .nav-link:hover,
    .navbar-nav .show > .nav-link {
      color: #ffffff !important;
    }
    .navbar-nav .nav-link.active {
      font-weight: 700;
      opacity: 1;
    }
    .navbar-nav .nav-link:not(.active) {
      opacity: 0.8;
    }
  "
  )),

  # ── Tab 1: Resource Explorer ───────────────────────────────────────────────
  nav_panel(
    title = tagList(bs_icon("search"), " Explorer"),
    value = "tab_explorer",
    layout_sidebar(
      sidebar = sidebar(
        width = 270,
        title = "Filter Resources",
        selectInput(
          "filter_phase",
          "Phase",
          choices = c(
            "All phases",
            setNames(
              sapply(resources, `[[`, "phase_id"),
              paste(
                sapply(resources, `[[`, "phase"),
                "·",
                sapply(resources, `[[`, "title")
              )
            )
          ),
          selected = "All phases"
        ),
        checkboxGroupInput(
          "filter_use",
          "Reading priority",
          choices = c(
            "Read all" = "all",
            "Read most" = "most",
            "Selected parts" = "parts",
            "Save for later" = "later"
          ),
          selected = c("all", "most", "parts", "later")
        ),
        hr(),
        textInput(
          "search_text",
          "Search titles",
          placeholder = "e.g. ggplot, tidyverse…"
        )
      ),
      layout_column_wrap(width = 1, fill = FALSE, uiOutput("explorer_cards"))
    )
  ),

  # ── Tab 2: Learning Plan ───────────────────────────────────────────────────
  nav_panel(
    title = tagList(bs_icon("map"), " Learning Plan"),
    value = "tab_plan",
    page_fillable(
      layout_column_wrap(
        width = 1 / 3,
        fill = FALSE,
        value_box(
          title = "Total resources",
          value = nrow(all_books),
          showcase = bs_icon("journal-bookmark"),
          theme = "primary"
        ),
        value_box(
          title = "Phases",
          value = length(resources),
          showcase = bs_icon("flag"),
          theme = "success"
        ),
        value_box(
          title = "Estimated timeline",
          value = "12–18 months",
          showcase = bs_icon("calendar3"),
          theme = "info"
        )
      ),
      card(
        card_header(
          bs_icon("signpost-split"),
          " Phase Roadmap",
          class = "d-flex align-items-center gap-2"
        ),
        full_screen = TRUE,
        uiOutput("phase_roadmap")
      )
    )
  ),

  # ── Tab 3: Hockey Datasets ─────────────────────────────────────────────────
  nav_panel(
    title = tagList(bs_icon("database"), " Hockey Data"),
    value = "tab_data",
    layout_sidebar(
      sidebar = sidebar(
        width = 270,
        title = "Datasets",
        p(
          "All datasets pre-loaded from the ",
          tags$strong("ISAR"),
          " package —",
          " no internet connection required.",
          style = "font-size:12px;color:#555;margin-bottom:10px;"
        ),
        radioButtons(
          "selected_dataset",
          label = NULL,
          choices = dataset_names,
          selected = 1
        ),
        hr(),
        div(
          style = "font-size:12px;color:#555;",
          bs_icon("info-circle"),
          " ",
          tags$strong("ISAR"),
          " = Introduction to Sports Analytics with R ",
          tags$em("(Elmore & Urbaczewski, 2024)"),
          " — the Phase 4 textbook."
        )
      ),
      uiOutput("dataset_panel")
    )
  ),

  # ── Tab 4: Progress Tracker ────────────────────────────────────────────────
  nav_panel(
    title = tagList(bs_icon("check2-circle"), " Progress"),
    value = "tab_progress",
    layout_sidebar(
      sidebar = sidebar(
        width = 260,
        title = "My Progress",
        p(
          "Track your reading progress. Check off resources as you work through them.",
          style = "font-size:13px;color:#555;"
        ),
        hr(),
        uiOutput("progress_summary_sidebar"),
        hr(),
        actionButton(
          "reset_progress",
          "Reset all progress",
          class = "btn-sm btn-outline-danger w-100",
          icon = icon("rotate-left")
        )
      ),
      layout_column_wrap(
        width = 1 / 2,
        fill = FALSE,
        card(
          card_header(
            bs_icon("bar-chart-fill"),
            " Progress Overview",
            class = "d-flex align-items-center gap-2"
          ),
          full_screen = TRUE,
          plotOutput("progress_chart", height = "320px")
        ),
        card(
          card_header(
            bs_icon("list-check"),
            " Reading List",
            class = "d-flex align-items-center gap-2"
          ),
          full_screen = TRUE,
          uiOutput("reading_list_ui")
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(
    tags$a(
      href = "https://www.bigbookofr.com",
      target = "_blank",
      class = "nav-link",
      bs_icon("box-arrow-up-right"),
      " Big Book of R"
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {
  progress <- reactiveVal(
    setNames(rep("not_started", nrow(all_books)), all_books$title)
  )

  notes <- reactiveVal(
    setNames(rep("", nrow(all_books)), all_books$title)
  )

  # ── Tab 1: Explorer ────────────────────────────────────────────────────────

  filtered_resources <- reactive({
    ph <- input$filter_phase
    use_f <- input$filter_use
    txt <- tolower(trimws(input$search_text))
    lapply(resources, function(ph_data) {
      if (ph != "All phases" && ph_data$phase_id != ph) {
        return(NULL)
      }
      books_f <- Filter(
        function(b) {
          (b$use %in% use_f) && (txt == "" || grepl(txt, tolower(b$title)))
        },
        ph_data$books
      )
      if (length(books_f) == 0) {
        return(NULL)
      }
      modifyList(ph_data, list(books = books_f))
    })
  })

  output$explorer_cards <- renderUI({
    phases_to_show <- Filter(Negate(is.null), filtered_resources())
    if (length(phases_to_show) == 0) {
      return(p(
        "No resources match your filters.",
        style = "color:#888;padding:1rem;"
      ))
    }
    tagList(lapply(phases_to_show, function(ph) {
      tagList(
        div(
          style = "margin-bottom:0.25rem;",
          tags$span(
            ph$phase,
            style = paste0(
              "background:",
              ph$bg,
              ";color:",
              ph$color,
              ";",
              "font-size:11px;font-weight:600;padding:2px 10px;",
              "border-radius:20px;display:inline-block;margin-right:6px;"
            )
          ),
          tags$span(ph$title, style = "font-size:14px;font-weight:500;"),
          tags$span(
            ph$sub,
            style = "font-size:12px;color:#888;margin-left:6px;"
          )
        ),
        layout_column_wrap(
          width = "420px",
          fill = FALSE,
          !!!lapply(ph$books, function(b) {
            card(
              style = if (b$featured) {
                paste0("border:2px solid ", ph$color, ";")
              } else {
                ""
              },
              card_header(
                class = "d-flex align-items-center gap-2 py-2",
                if (b$featured) {
                  bs_icon(
                    "star-fill",
                    title = "Featured",
                    style = paste0("color:", ph$color)
                  )
                } else {
                  bs_icon("journal")
                },
                tags$span(
                  b$title,
                  style = "font-size:13px;font-weight:500;flex:1;"
                ),
                badge_html(b$use)
              ),
              card_body(
                class = "py-2",
                tags$p(
                  b$verdict,
                  style = "font-size:12px;font-weight:500;margin-bottom:6px;"
                ),
                tags$p(
                  b$desc,
                  style = "font-size:12px;color:#555;margin-bottom:8px;"
                ),
                if (!is.null(b$sport) && b$sport != "") {
                  div(
                    class = "p-2 rounded",
                    style = "background:#f0f7f4;border-left:3px solid #1D9E75;",
                    bs_icon(
                      "trophy",
                      style = "color:#1D9E75;margin-right:4px;"
                    ),
                    tags$span(b$sport, style = "font-size:12px;color:#333;")
                  )
                } else {
                  NULL
                }
              ),
              card_footer(
                class = "d-flex justify-content-between align-items-center py-1",
                tags$a(
                  href = b$url,
                  target = "_blank",
                  class = "btn btn-sm btn-outline-primary",
                  bs_icon("box-arrow-up-right"),
                  " Open resource"
                ),
                if (length(b$sections) > 0) {
                  popover(
                    bs_icon(
                      "list-ul",
                      title = paste("What to read in", b$title)
                    ),
                    tags$strong("What to read"),
                    tags$ul(
                      style = "font-size:12px;padding-left:1rem;margin:0;",
                      lapply(b$sections, function(s) {
                        tags$li(
                          style = paste0(
                            "color:",
                            if (s$y) "#085041" else "#999",
                            ";margin-bottom:4px;"
                          ),
                          if (!s$y) tags$s(s$t) else s$t
                        )
                      })
                    ),
                    placement = "left"
                  )
                } else {
                  NULL
                }
              )
            )
          })
        ),
        tags$hr(style = "margin:1rem 0 1.25rem 0;")
      )
    }))
  })

  # ── Tab 2: Learning Plan ───────────────────────────────────────────────────

  output$phase_roadmap <- renderUI({
    tagList(lapply(seq_along(resources), function(i) {
      ph <- resources[[i]]
      div(
        class = "d-flex align-items-start gap-3 mb-4",
        div(
          class = "d-flex flex-column align-items-center",
          div(
            as.character(i),
            style = paste0(
              "width:36px;height:36px;border-radius:50%;",
              "background:",
              ph$color,
              ";color:#fff;display:flex;",
              "align-items:center;justify-content:center;",
              "font-size:14px;font-weight:700;flex-shrink:0;"
            )
          ),
          if (i < length(resources)) {
            div(
              style = paste0(
                "width:2px;height:60px;background:",
                ph$bg,
                ";margin-top:4px;"
              )
            )
          } else {
            NULL
          }
        ),
        div(
          style = "flex:1;",
          div(
            style = "margin-bottom:6px;",
            tags$span(
              ph$phase,
              style = paste0(
                "background:",
                ph$bg,
                ";color:",
                ph$color,
                ";",
                "font-size:12px;font-weight:600;padding:2px 10px;",
                "border-radius:20px;margin-right:8px;"
              )
            ),
            tags$strong(ph$title, style = "font-size:14px;"),
            tags$span(
              ph$sub,
              style = "font-size:12px;color:#888;margin-left:8px;"
            )
          ),
          div(
            class = "d-flex gap-2 flex-wrap",
            lapply(ph$books, function(b) {
              div(
                class = "p-2 rounded d-flex align-items-center gap-2",
                style = paste0(
                  "background:",
                  ph$bg,
                  ";",
                  "border:",
                  if (b$featured) {
                    paste0("1.5px solid ", ph$color)
                  } else {
                    "1px solid rgba(0,0,0,0.1)"
                  },
                  ";",
                  "font-size:12px;max-width:280px;"
                ),
                if (b$featured) {
                  bs_icon(
                    "star-fill",
                    title = "Featured",
                    style = paste0("color:", ph$color, ";flex-shrink:0;")
                  )
                } else {
                  bs_icon("journal", style = "opacity:0.5;flex-shrink:0;")
                },
                div(
                  div(b$title, style = "font-weight:500;line-height:1.3;"),
                  badge_html(b$use)
                )
              )
            })
          )
        )
      )
    }))
  })

  # ── Tab 3: Hockey Datasets ─────────────────────────────────────────────────

  output$dataset_panel <- renderUI({
    idx <- as.integer(input$selected_dataset)
    if (is.na(idx) || idx < 1 || idx > length(datasets_meta)) {
      return(NULL)
    }
    ds <- datasets_meta[[idx]]

    tagList(
      # Row 1: overview + column glossary
      layout_column_wrap(
        width = 1 / 2,
        fill = FALSE,
        card(
          card_header(
            class = "d-flex align-items-center gap-2 fw-semibold",
            tags$span(ds$emoji, style = "font-size:18px;"),
            ds$name,
            level_badge(ds$level),
            tags$span(
              paste0(ds$rows, " rows · ", ds$cols_n, " cols"),
              style = "font-size:11px;color:#888;margin-left:auto;"
            )
          ),
          card_body(
            tags$p(
              ds$desc,
              style = "font-size:13px;line-height:1.65;margin-bottom:12px;"
            ),
            div(
              class = "alert alert-info p-2 d-flex align-items-center gap-2",
              style = "font-size:12px;",
              bs_icon("box"),
              tags$span("Source package: "),
              tags$code(ds$pkg),
              tags$span("·"),
              tags$code(paste0(
                'data("',
                sub("_clean$", "", ds$key),
                '", package = "ISAR")'
              ))
            )
          )
        ),
        card(
          card_header(
            bs_icon("table"),
            " Column Glossary",
            class = "d-flex align-items-center gap-2"
          ),
          card_body(
            tags$table(
              class = "table table-sm table-hover",
              style = "font-size:12px;margin-bottom:0;",
              tags$thead(tags$tr(
                tags$th("Column"),
                tags$th("What it means")
              )),
              tags$tbody(lapply(ds$col_glossary, function(g) {
                tags$tr(
                  tags$td(tags$code(g$col)),
                  tags$td(g$def, style = "color:#444;")
                )
              }))
            )
          )
        )
      ),
      # Row 2: live data preview
      card(
        card_header(
          bs_icon("eye"),
          " Live Data Preview",
          class = "d-flex align-items-center gap-2"
        ),
        full_screen = TRUE,
        card_body(class = "p-0", DTOutput("data_preview", height = "340px"))
      ),
      # Row 3: exercises
      card(
        card_header(
          bs_icon("journal-code"),
          " Resource Exercises",
          class = "d-flex align-items-center gap-2"
        ),
        full_screen = TRUE,
        card_body(
          p(
            "Copy any exercise code into your R console to try it immediately.",
            style = "font-size:12px;color:#666;margin-bottom:12px;"
          ),
          uiOutput("exercise_cards")
        )
      )
    )
  })

  output$data_preview <- renderDT({
    idx <- as.integer(input$selected_dataset)
    if (is.na(idx)) {
      return(NULL)
    }
    ds <- datasets_meta[[idx]]
    datatable(
      ds$data,
      rownames = FALSE,
      options = list(
        pageLength = 8,
        scrollX = TRUE,
        dom = "tip",
        ordering = TRUE,
        autoWidth = FALSE
      ),
      class = "table table-sm table-hover"
    )
  })

  output$exercise_cards <- renderUI({
    idx <- as.integer(input$selected_dataset)
    if (is.na(idx)) {
      return(NULL)
    }
    ds <- datasets_meta[[idx]]

    # Find phase colors for badges
    phase_lookup <- setNames(
      lapply(resources, function(ph) list(bg = ph$bg, color = ph$color)),
      sapply(resources, `[[`, "phase")
    )

    tagList(lapply(seq_along(ds$exercises), function(ei) {
      ex <- ds$exercises[[ei]]
      pcfg <- phase_lookup[[ex$phase]] %||% list(bg = "#f0f0f0", color = "#333")
      card(
        class = "mb-3",
        style = paste0("border-left:4px solid ", pcfg$color, ";"),
        card_body(
          div(
            class = "d-flex align-items-center gap-2 mb-2",
            tags$span(
              ex$phase,
              style = paste0(
                "background:",
                pcfg$bg,
                ";color:",
                pcfg$color,
                ";",
                "font-size:11px;font-weight:600;padding:2px 8px;border-radius:20px;"
              )
            ),
            tags$span(
              ex$book,
              style = "font-size:12px;color:#555;font-style:italic;"
            ),
            tags$span(
              paste0("Exercise ", ei),
              style = "font-size:11px;color:#aaa;margin-left:auto;"
            )
          ),
          tags$strong(
            ex$title,
            style = "font-size:13px;display:block;margin-bottom:4px;"
          ),
          tags$p(
            ex$desc,
            style = "font-size:12px;color:#555;margin-bottom:8px;"
          ),
          tags$pre(
            class = "p-3 rounded mb-0",
            style = paste0(
              "background:#f8f9fa;font-size:12px;",
              "white-space:pre-wrap;border:1px solid #e9ecef;"
            ),
            ex$code
          )
        )
      )
    }))
  })

  # ── Tab 4: Progress Tracker ────────────────────────────────────────────────

  output$reading_list_ui <- renderUI({
    prog <- progress()
    nts <- notes()
    tagList(lapply(resources, function(ph) {
      tagList(
        div(
          class = "mt-3 mb-1",
          tags$span(
            ph$phase,
            style = paste0(
              "background:",
              ph$bg,
              ";color:",
              ph$color,
              ";",
              "font-size:11px;font-weight:600;padding:2px 8px;",
              "border-radius:20px;margin-right:6px;"
            )
          ),
          tags$strong(ph$title, style = "font-size:13px;")
        ),
        lapply(ph$books, function(b) {
          cur <- prog[[b$title]] %||% "not_started"
          note_val <- nts[[b$title]] %||% ""
          prog_id <- paste0("prog_", make.names(b$title))
          note_id <- paste0("note_", make.names(b$title))
          has_note <- nchar(trimws(note_val)) > 0

          div(
            style = "border-bottom:1px solid #f0f0f0;padding:6px 0 4px 0;",
            # Status + title row
            div(
              class = "d-flex align-items-center gap-2",
              selectInput(
                inputId = prog_id,
                label = NULL,
                choices = c(
                  "Not started" = "not_started",
                  "In progress" = "in_progress",
                  "Completed" = "completed"
                ),
                selected = cur,
                width = "160px"
              ),
              div(
                style = "flex:1;min-width:0;",
                tags$span(b$title, style = "font-size:12px;font-weight:500;"),
                tags$br(),
                badge_html(b$use)
              ),
              # Notes toggle — amber when a note exists
              tags$button(
                class = paste0(
                  "btn btn-sm ",
                  if (has_note) "btn-warning" else "btn-outline-secondary"
                ),
                style = "font-size:11px;white-space:nowrap;flex-shrink:0;",
                `data-bs-toggle` = "collapse",
                `data-bs-target` = paste0(
                  "#notecollapse_",
                  make.names(b$title)
                ),
                `aria-expanded` = tolower(as.character(has_note)),
                if (has_note) {
                  tagList(
                    bs_icon("sticky-fill", title = "Notes saved"),
                    " Notes"
                  )
                } else {
                  tagList(bs_icon("sticky", title = "Add notes"), " Notes")
                }
              )
            ),
            # Collapsible notes textarea
            div(
              id = paste0("notecollapse_", make.names(b$title)),
              class = paste0("collapse", if (has_note) " show" else ""),
              div(
                class = "pt-2 pb-1",
                style = paste0(
                  "border-left:3px solid ",
                  ph$color,
                  ";padding-left:10px;margin-left:4px;"
                ),
                tags$textarea(
                  id = note_id,
                  class = "form-control form-control-sm",
                  style = paste0(
                    "font-size:12px;resize:vertical;",
                    "min-height:64px;background:#fffef5;border-color:#ffe58f;"
                  ),
                  placeholder = "Jot down takeaways, questions, or things to revisit…",
                  note_val
                )
              )
            )
          )
        })
      )
    }))
  })

  # Sync progress status dropdowns
  observe({
    prog <- progress()
    for (b in all_books$title) {
      val <- input[[paste0("prog_", make.names(b))]]
      if (!is.null(val) && !identical(prog[[b]], val)) prog[[b]] <- val
    }
    progress(prog)
  })

  # Sync notes textareas
  observe({
    nts <- notes()
    for (b in all_books$title) {
      val <- input[[paste0("note_", make.names(b))]]
      if (!is.null(val) && !identical(nts[[b]], val)) nts[[b]] <- val
    }
    notes(nts)
  })

  observeEvent(input$reset_progress, {
    init_prog <- setNames(rep("not_started", nrow(all_books)), all_books$title)
    init_notes <- setNames(rep("", nrow(all_books)), all_books$title)
    progress(init_prog)
    notes(init_notes)
    for (b in all_books$title) {
      updateSelectInput(
        session,
        paste0("prog_", make.names(b)),
        selected = "not_started"
      )
    }
  })

  output$progress_summary_sidebar <- renderUI({
    prog <- progress()
    n_done <- sum(prog == "completed")
    n_wip <- sum(prog == "in_progress")
    n_tot <- length(prog)
    pct <- round(n_done / n_tot * 100)
    div(
      style = "font-size:13px;",
      div(
        class = "d-flex justify-content-between",
        tags$span("Completed:"),
        tags$strong(paste0(n_done, " / ", n_tot))
      ),
      div(
        class = "progress mt-1 mb-2",
        style = "height:8px;",
        div(
          class = "progress-bar bg-success",
          style = paste0("width:", pct, "%;"),
          role = "progressbar"
        )
      ),
      div(
        class = "d-flex justify-content-between",
        tags$span("In progress:"),
        tags$strong(n_wip)
      )
    )
  })

  output$progress_chart <- renderPlot({
    prog <- progress()
    all_books |>
      mutate(
        status = factor(
          prog[title],
          levels = c("not_started", "in_progress", "completed"),
          labels = c("Not started", "In progress", "Completed")
        ),
        phase = factor(phase, levels = sapply(resources, `[[`, "phase"))
      ) |>
      count(phase, status) |>
      ggplot(aes(x = n, y = phase, fill = status)) +
      geom_col(position = "stack", width = 0.6) +
      scale_fill_manual(
        values = c(
          "Not started" = "#e9ecef",
          "In progress" = "#74c0e8",
          "Completed" = "#1D9E75"
        )
      ) +
      labs(
        x = "Number of resources",
        y = NULL,
        fill = NULL,
        title = "Reading progress by phase"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "bottom",
        panel.grid.major.y = element_blank(),
        plot.title = element_text(size = 13, face = "bold")
      )
  })
}

shinyApp(ui, server)
