# Builds the processed 2013 data from the raw field files in data/raw/ and writes them to data/processed/.
# Run from the project root: Rscript scripts/build_data.R
#  1. live focal observations (Behav. obs. data 2013.xlsx): time-entry corrections, bouts, agonistic interactions, session effort
#  2. territory: distance to lek center from the 2013 perch coordinates (LBH coords data.xlsx)
#  3. video interactions (LBHVideoLog-2013-2014.xlsx, sheet Cuts), duplicates removed
#  4. combined live + video interactions with intruder identity, day and intruder class
#  5. per-bird morphology (LBH_todo.csv, bill-tip photographs)
suppressMessages({library(readxl); library(dplyr); library(tidyr)})
RAWD <- "data/raw"; OUT <- "data/processed"; dir.create(OUT, showWarnings = FALSE)
RAW <- file.path(RAWD, "Behav. obs. data 2013.xlsx")
VID <- file.path(RAWD, "LBHVideoLog-2013-2014.xlsx")
COORDS <- file.path(RAWD, "LBH coords data.xlsx")
sink(file.path(OUT, "build_data_log.txt"), split = TRUE)

# ================= 2. territory: distance to lek center =================
# Each male's position is the mean of his 2013 perch coordinates (by bird ID); the lek center is the mean of all males' positions in the lek.
# Points labelled GRID or JUAN (grid markers, unresolved identity) are excluded.
co_all <- suppressMessages(read_excel(COORDS))
co13 <- co_all %>% filter(format(as.Date(Date), "%Y") == "2013", Lek %in% c("CCL", "LOC", "SUR")) %>%
  transmute(Lek, id = suppressWarnings(as.numeric(`Bird ID`)), col = toupper(trimws(`Color code`)), X, Y) %>%
  filter(!is.na(X), !col %in% c("GRID", "JUAN")) %>%
  # three CCL points entered with ID 187 but color YGY lie among the perches of male 144 (YGY), 43 m from those of 187
  mutate(id = ifelse(Lek == "CCL" & id %in% 187 & col %in% "YGY", 144, id))
# points without a valid ID take the ID most often recorded with their color in the same lek
col2id <- co13 %>% filter(!is.na(id), id > 0, !is.na(col)) %>% count(Lek, col, id) %>% group_by(Lek, col) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>% ungroup() %>% select(Lek, col, id_col = id)
co13 <- co13 %>% left_join(col2id, by = c("Lek", "col")) %>% mutate(id = ifelse(is.na(id) | id <= 0, id_col, id)) %>% filter(!is.na(id))
# Males re-banded during the season (SUR 54: PRG then WYW; SUR 179: BRB then GWR) keep one position and both colors.
pos <- co13 %>% group_by(Lek, id) %>% summarise(n_perches = n(), X = mean(X), Y = mean(Y), colors = paste(sort(unique(na.omit(col))), collapse = "/"), .groups = "drop") %>%
  group_by(Lek) %>% mutate(distlek = sqrt((X - mean(X))^2 + (Y - mean(Y))^2)) %>% ungroup() %>% mutate(distlek_source = "perch coordinates")
# Male SUR 176 (GPY) has no perch coordinates; his stored distance (41 m, Territorial_Characteristics_SUR_CCL_LOC.csv) is added and flagged.
pos <- bind_rows(pos, data.frame(Lek = "SUR", id = 176, n_perches = 0, colors = "GPY", distlek = 41, distlek_source = "stored value (no perch coordinates)"))
# one row per color (a re-banded male has two), each carrying the male's position and distance
terr_tab <- co13 %>% filter(!is.na(col)) %>% distinct(Lek, id, col) %>% bind_rows(data.frame(Lek = "SUR", id = 176, col = "GPY")) %>%
  left_join(pos, by = c("Lek", "id"))
ta <- read.csv(file.path(RAWD, "Territorial_Characteristics_SUR_CCL_LOC.csv")) %>% transmute(Lek, col = Color.code, areas)
terr_tab <- terr_tab %>% left_join(ta, by = c("Lek", "col"))
write.csv(terr_tab %>% select(Lek, id, col, colors, n_perches, X, Y, distlek, distlek_source, areas), file.path(OUT, "territories_2013.csv"), row.names = FALSE)
cat("Territorial males:", n_distinct(paste(terr_tab$Lek, terr_tab$id)), "| colors:", nrow(terr_tab), "| with area:", sum(!is.na(terr_tab$areas)), "\n")

# ================= 1. live focal observations =================
b <- read_excel(RAW, sheet = "behavior data", col_types = "text")

# ---------------- time-entry corrections ----------------
# Bouts whose end time precedes their start time are corrected with the reading that fits
# the neighboring bouts: (1) end about one hour early -> add the hour back; (2) start and end
# swapped -> swap; (3) minute typo in the end time -> smallest minute that puts the end after
# the start (when the wrong end was also copied as the next bout's start, both are corrected).
hms <- function(x) { p <- as.numeric(strsplit(x, ":")[[1]]); (p[1] * 3600 + p[2] * 60 + p[3]) / 86400 }
b$row <- seq_len(nrow(b)); st <- as.numeric(b$`Start time`); en <- as.numeric(b$`End time`)
fixes <- data.frame(row = integer(), rule = character(), stringsAsFactors = FALSE)
# Typos identified in the over-long sessions (checked against the neighboring bouts)
manual <- list(c(846, "start", "07:40:39", "swapped digits in start (07:04 -> 07:40)"),
               c(851, "end",   "08:07:32", "hour typo in end"),
               c(852, "start", "08:09:06", "hour typo in start"),
               c(878, "start", "07:58:04", "minute typo in start"),
               c(880, "start", "08:03:56", "hour typo in start"),
               c(330, "end",   "08:33:12", "minute typo in end (contained the next three bouts)"))
for (m in manual) { i <- as.integer(m[1]); if (m[2] == "start") st[i] <- hms(m[3]) else en[i] <- hms(m[3])
  fixes[nrow(fixes) + 1, ] <- list(i, paste0(m[4], " -> ", m[3])) }
b$`focal bird`[b$`focal bird` == "GYP"] <- "GPY"   # session 55: same male as GPY in the session sheet
for (i in which(en < st)) {
  if ((st[i] - en[i]) * 86400 > 3000) { en[i] <- en[i] + 1 / 24; fixes[nrow(fixes) + 1, ] <- list(i, "hour typo: +1 h") }
}
for (i in c(18, 28, 324, 562, 709, 801, 891, 1031)) {
  tmp <- st[i]; st[i] <- en[i]; en[i] <- tmp; fixes[nrow(fixes) + 1, ] <- list(i, "start and end swapped") }
minute_fix <- list(c(423, "08:55:23"), c(444, "07:34:54"), c(599, "08:05:06"), c(911, "08:48:26"))
for (m in minute_fix) { i <- as.integer(m[1]); en[i] <- hms(m[2]); fixes[nrow(fixes) + 1, ] <- list(i, paste("minute typo in end time ->", m[2]))
  if (i %in% c(444, 599)) { st[i + 1] <- hms(m[2]); fixes[nrow(fixes) + 1, ] <- list(i + 1, paste("start copied from corrected end ->", m[2])) } }
stopifnot(sum(en < st, na.rm = TRUE) == 0)
f_hms <- function(v) { v <- round(v * 86400); sprintf("%02d:%02d:%02d", v %/% 3600, (v %% 3600) %/% 60, v %% 60) }
fixes <- fixes %>% mutate(session = b$`ID session`[row], focal = b$`focal bird`[row],
                          start_raw = f_hms(as.numeric(b$`Start time`[row])), end_raw = f_hms(as.numeric(b$`End time`[row])),
                          start_fixed = f_hms(st[row]), end_fixed = f_hms(en[row]), dur_fixed_s = round((en[row] - st[row]) * 86400)) %>% arrange(row)
write.csv(fixes, file.path(OUT, "time_corrections.csv"), row.names = FALSE)
b$`Start time` <- as.character(st); b$`End time` <- as.character(en)
s <- read_excel(RAW, sheet = "Session data",  col_types = "text")
# all territorial males, including SUR 176 (GPY), who has no perch coordinates
terr_live <- terr_tab %>% transmute(Lek, Color.code = col, distlek, areas)
# ---------------- sessions ----------------
# Session windows: the raw start/end from the session sheet are kept, and fixed start/end
# columns correct the sessions whose logged bouts fall outside the recorded window.
f_hms2 <- function(v) ifelse(is.na(v), NA, { v <- round(v * 86400); sprintf("%02d:%02d:%02d", v %/% 3600, (v %% 3600) %/% 60, v %% 60) })
session_fixes <- data.frame(
  session = c(8, 24, 34, 55, 69),
  start_fixed = c(NA, "07:30:57", "08:00:06", "07:07:00", NA),
  end_fixed   = c("09:55:00", NA, "09:03:46", "08:07:00", "09:19:10"),
  session_fix_note = c("logged continuously until 09:55 (sheet: 09:46)",
                       "first bouts at 07:30:57, before the sheet start (07:36)",
                       "bouts run 08:00:06-09:03:46 (sheet: 07:49-08:49)",
                       "sheet times one hour late; bouts run 07:28-08:09",
                       "second bout ends 09:19:10, after the sheet end (09:00)"),
  stringsAsFactors = FALSE)
sess <- s %>% transmute(session = as.integer(`Session ID`), observer = Observer, Lek, focal = Colors,
                        s0 = as.numeric(`Start time`), s1 = as.numeric(`End time`)) %>%
  filter(!is.na(session)) %>% left_join(session_fixes, by = "session") %>%
  mutate(s0_fixed = ifelse(is.na(start_fixed), s0, sapply(start_fixed, function(x) if (is.na(x)) NA else hms(x))),
         s1_fixed = ifelse(is.na(end_fixed),   s1, sapply(end_fixed,   function(x) if (is.na(x)) NA else hms(x))),
         session_start_raw = f_hms2(s0), session_end_raw = f_hms2(s1), session_s_raw = round((s1 - s0) * 86400),
         session_start_fixed = f_hms2(s0_fixed), session_end_fixed = f_hms2(s1_fixed),
         session_s = round((s1_fixed - s0_fixed) * 86400)) %>%
  select(session, observer, Lek, focal, session_start_raw, session_end_raw, session_s_raw,
         session_start_fixed, session_end_fixed, session_s_fixed = session_s, session_fix_note) %>%
  mutate(session_s = session_s_fixed)

# ---------------- bouts ----------------
count_tokens <- function(x) ifelse(is.na(x) | x %in% c("x", "xx", ""), 0L, lengths(strsplit(x, ",")))
count_perf   <- function(x, who) ifelse(is.na(x) | x %in% c("x", "xx", ""), 0L,
                                        sapply(strsplit(x, ","), function(t) sum(grepl(paste0("\\(?", who, "\\)?\\s*$"), trimws(t)))))
el <- c("TF", "FL", "PE", "SS", "BP", "GP", "BS", "CP", "SA")
bouts <- b %>%
  transmute(session = as.integer(`ID session`), observed = toupper(trimws(Observed)), Lek = `Lek`,
            focal = `focal bird`, intr_col = trimws(`Color code intruder male`), intr_id = `ID intruder male`,
            type = toupper(gsub("[ \"]", "", `Behavioral type`)), chase = trimws(Chase), comment,
            dur = (as.numeric(`End time`) - as.numeric(`Start time`)) * 86400,
            row = row, start = as.numeric(`Start time`), end = as.numeric(`End time`),
            across(all_of(el), ~ .x, .names = "raw_{.col}")) %>%
  mutate(across(starts_with("raw_"), count_tokens, .names = "n_{sub('raw_', '', .col)}"),
         n_elements_res = rowSums(across(starts_with("raw_"), ~ count_perf(.x, "r"))),
         n_elements_int = rowSums(across(starts_with("raw_"), ~ count_perf(.x, "i"))))
bouts$n_display <- rowSums(bouts[, paste0("n_", setdiff(el, "CP"))])
cat("Raw bouts:", nrow(bouts), "| missing times dropped:", sum(is.na(bouts$dur)), "\n")
cat("time-entry corrections:", nrow(fixes), "(see time_corrections.csv)\n"); print(fixes, row.names = FALSE)
bouts <- bouts %>% filter(!is.na(dur), focal != "JUAN", !is.na(session))

territorial <- terr_live %>% transmute(Lek, intr_col = Color.code, territorial = TRUE)
bouts <- bouts %>%
  mutate(coded_interaction = grepl("ID|IN|SI|QI", type),
         focal_absent = grepl("SI|QI", type),
         singing = grepl("RS", type),
         chase_any = !(is.na(chase) | chase %in% c("x", "")),
         chase_focal = grepl("^FI", chase), chase_intruder = grepl("^IF", chase), chase_join = chase == "JC",
         possible_interaction = !coded_interaction & (chase_any | !(intr_col %in% c("x", NA))),
         interaction = coded_interaction | possible_interaction) %>%
  left_join(territorial, by = c("Lek", "intr_col")) %>%
  mutate(intruder = case_when(
    !interaction ~ "none",
    intr_col %in% c("U", "Unmarked", "Unknown") ~ "Floater (unmarked)",
    intr_col %in% c("x", "N", "Marked, unknown", "JUAN") | is.na(intr_col) ~ "Unidentified",
    territorial %in% TRUE ~ "Neighbor (territorial)",
    TRUE ~ "Banded non-territorial"))

# ---------------- interaction data ----------------
inter <- bouts %>% filter(interaction)
cat("\n== Agonistic interactions: behavioral type ID, IN, SI or QI, plus bouts with a chase or a named intruder ==\n")
print(inter %>% count(intruder, source = ifelse(coded_interaction, "coded ID/IN/SI/QI", "chase or named intruder")))
cat("\nBy intruder class:\n")
print(inter %>% group_by(intruder) %>%
        summarise(n = n(), males = n_distinct(paste(Lek, focal)), median_dur = median(dur),
                  any_display = mean(n_display > 0), mean_display = mean(n_display),
                  chase = mean(chase_any), focal_chases = mean(chase_focal), intruder_chases = mean(chase_intruder),
                  focal_absent = mean(focal_absent), copulation = sum(n_CP > 0), .groups = "drop") %>%
        mutate(across(where(is.double), ~ round(.x, 2))), width = 200)
cat("\nElement occurrences attributed to performer: resident", sum(inter$n_elements_res),
    "| intruder", sum(inter$n_elements_int), "| total", sum(inter$n_display + inter$n_CP), "\n")

# ---------------- session-level effort and presence ----------------
# Time is the union of bout intervals, so overlapping or nested bouts are counted once
union_s <- function(st, en) { if (!length(st)) return(0); o <- order(st); st <- st[o]; en <- en[o]
  tot <- 0; cs <- st[1]; ce <- en[1]
  for (k in seq_along(st)[-1]) { if (st[k] <= ce) ce <- max(ce, en[k]) else { tot <- tot + (ce - cs); cs <- st[k]; ce <- en[k] } }
  (tot + (ce - cs)) * 86400 }
ses <- bouts %>% group_by(session, Lek, focal) %>%
  summarise(logged_s = union_s(start, end), sing_s = union_s(start[singing], end[singing]),
            detected_s = union_s(start[observed %in% c("Y") | singing], end[observed %in% c("Y") | singing]),
            absent_s = union_s(start[focal_absent | (grepl("NS", type) & observed %in% "N")], end[focal_absent | (grepl("NS", type) & observed %in% "N")]),
            n_floater = sum(intruder == "Floater (unmarked)"), n_neighbor = sum(intruder == "Neighbor (territorial)"),
            n_inter = sum(interaction), .groups = "drop") %>%
  inner_join(sess %>% select(-Lek, -focal), by = "session") %>%
  filter(session_s > 600) %>%
  mutate(male = paste(Lek, focal), hours = session_s / 3600,
         sing_prop = pmin(sing_s / session_s, 1), present_prop = pmin(detected_s / session_s, 1),
         sing_prop_logged = sing_s / logged_s, present_prop_logged = pmin(detected_s / logged_s, 1)) %>%
  left_join(terr_live %>% transmute(Lek, focal = Color.code, distlek, areas), by = c("Lek", "focal"))
cat("\n== Sessions ==\n"); cat("sessions:", nrow(ses), "| males:", n_distinct(ses$male),
                                "| with lek position:", sum(!is.na(ses$distlek)), "sessions /", n_distinct(ses$male[!is.na(ses$distlek)]), "males\n")
cat("hours observed:", round(sum(ses$hours), 1), "| median logged share of session:", round(median(ses$logged_s / ses$session_s), 2), "\n")
print(ses %>% summarise(across(c(sing_prop, present_prop, sing_prop_logged, present_prop_logged), ~ round(median(.x), 2))))
per_male <- ses %>% group_by(male, Lek, distlek, areas) %>%
  summarise(sessions = n(), hours = sum(hours), sing_prop = sum(sing_s) / sum(session_s),
            present_prop = sum(detected_s) / sum(session_s),
            floaters_per_h = sum(n_floater) / sum(hours), neighbors_per_h = sum(n_neighbor) / sum(hours), .groups = "drop")
cat("\nPer male:\n"); print(per_male %>% mutate(across(where(is.double), ~ round(.x, 2))) %>% arrange(Lek, distlek), n = 50, width = 200)
write.csv(inter, file.path(OUT, "interactions_live_2013.csv"), row.names = FALSE)
write.csv(ses, file.path(OUT, "sessions_2013.csv"), row.names = FALSE)

# ================= 3. video interactions =================
x <- read_excel(VID, sheet = "Cuts", col_types = "text")
cat("cuts in sheet:", nrow(x), "\n")
# File names: <focal ID>.<lek>.<year>.<month>.<day>.<hh>.<mm>[.(<part>)]-C<k>  (experiment videos use other names)
pat <- "^([0-9]+)\\.([A-Za-z0-9]+)\\.(20[0-9]{2})\\.([0-9]{1,2})\\.([0-9]{1,2})\\.([0-9]{1,2})\\.([0-9]{1,2})"
m <- regmatches(x$`Original video file`, regexec(pat, x$`Original video file`))
ok <- lengths(m) == 8
cat("cuts with a standard video name:", sum(ok), "| other names (decoy/other experiments, excluded):", sum(!ok), "\n")
print(head(unique(x$`Original video file`[!ok]), 10))
x <- x[ok, ]; m <- do.call(rbind, m[ok])
num <- function(v) suppressWarnings(as.numeric(v))
el <- c("TF", "FL", "PE", "SS", "BP", "GP", "BS", "CP", "SA")
count_tokens <- function(v) ifelse(is.na(v) | trimws(v) %in% c("x", "X", "xx", "", "0", "-", "N/A"), 0L, lengths(strsplit(v, ",")))
v <- x %>% mutate(focal_id = as.numeric(m[, 2]), Lek = toupper(sub("SURA", "SUR", toupper(m[, 3]))), year = as.integer(m[, 4]),
                  date = as.Date(sprintf("%s-%s-%s", m[, 4], m[, 5], m[, 6])),
                  vstart = (as.numeric(m[, 7]) * 3600 + as.numeric(m[, 8]) * 60) / 86400,
                  off0 = num(`Start time`), off1 = num(`End time`), tot = num(`Total time`),
                  # Two coding formats: older rows give the duration in "Total time" (their "End time" is the cut's position in the video);
                  # newer rows give start and end within the video. Some end times were typed as hh:mm instead of mm:ss
                  # (e.g. "25:09:00" for 00:25:09): when end - start exceeds 1 h, the end is divided by 60.
                  off1_fix = ifelse(!is.na(off0) & !is.na(off1) & (off1 - off0) > 1 / 24 & off1 / 60 > off0, off1 / 60, off1),
                  dur = case_when(!is.na(tot) ~ tot * 86400,
                                  !is.na(off0) & !is.na(off1_fix) & off1_fix >= off0 ~ (off1_fix - off0) * 86400, TRUE ~ NA_real_),
                  abs_start = vstart + ifelse(is.na(off0), off1 - ifelse(is.na(tot), 0, tot), off0),
                  intr_col = trimws(`Color code intruder male`), intr_id = num(`ID intruder male`),
                  type = toupper(gsub("[ \"]", "", `Behavioral type`)), chase = trimws(Chase), cut = `Cut?`,
                  across(all_of(el), count_tokens, .names = "n_{.col}")) %>%
  filter(Lek %in% c("CCL", "LOC", "SUR"))
cat("cuts at the three study leks:", nrow(v), "\n"); print(table(v$Lek, v$year))

# Territorial males per lek and year (perch coordinates file): colors and bird IDs
co <- co_all
co$year <- as.integer(format(as.Date(co$Date), "%Y"))
terr <- co %>% filter(Lek %in% c("CCL", "LOC", "SUR"), year %in% c(2013, 2014)) %>%
  transmute(Lek, year, col = toupper(trimws(`Color code`)), id = num(`Bird ID`)) %>% distinct() %>%
  bind_rows(data.frame(Lek = "SUR", year = 2013L, col = "GPY", id = 176))   # territorial male without perch coordinates
cat("\nterritorial males in coordinates file:\n"); print(terr %>% group_by(Lek, year) %>% summarise(n_col = n_distinct(col), n_id = n_distinct(id[!is.na(id)]), .groups = "drop"))

# Coded interactions (same rule as the live data, coded types only)
v <- v %>% mutate(coded_interaction = grepl("ID|IN|SI|QI", type),
                  chase_any = !(is.na(chase) | chase %in% c("x", "X", "", "?")),
                  chase_focal = grepl("^FI", chase), chase_intruder = grepl("^IF", chase),
                  n_display = rowSums(across(all_of(paste0("n_", setdiff(el, "CP"))))))
vi <- v %>% filter(coded_interaction) %>% rowwise() %>%
  mutate(nb_id  = !is.na(intr_id) && any(terr$id[terr$Lek == Lek & terr$year == year] %in% intr_id, na.rm = TRUE),
         nb_col = toupper(intr_col) %in% terr$col[terr$Lek == Lek & terr$year == year]) %>% ungroup() %>%
  mutate(intruder = case_when(
    tolower(intr_col) %in% c("u", "unmarked", "unknown") ~ "Floater",
    is.na(intr_col) | tolower(intr_col) %in% c("x", "n", "marked, unknown", "juan", "") ~ "Unidentified",
    # alternative or multiple identities (e.g. "PGP or RBR", "GRG, WPW") cannot be assigned to one bird
    grepl(",| or |votacion", tolower(intr_col)) ~ "Unidentified",
    nb_id | nb_col ~ "Neighbor",
    TRUE ~ "Banded"),
    intr_id = ifelse(intruder == "Neighbor" & is.na(intr_id), NA, intr_id))
cat("\ncoded video interactions:", nrow(vi), "\n"); print(table(vi$intruder, paste(vi$Lek, vi$year)))
cat("banded non-territorial intruder colors:\n"); print(sort(table(vi$intr_col[vi$intruder == "Banded"]), decreasing = TRUE))
cat("missing duration:", sum(is.na(vi$dur)), "| zero duration:", sum(vi$dur == 0, na.rm = TRUE), "\n")

# Focal male colors (to share male identity with the live data and get lek position)
b <- read_excel(RAW, sheet = "behavior data", col_types = "text")
idmap <- b %>% transmute(Lek, focal = ifelse(`focal bird` == "GYP", "GPY", `focal bird`), focal_id = num(focal.bird.ID), Date = num(Date)) %>%
  filter(!is.na(focal_id)) %>% distinct(Lek, focal, focal_id)
idmap_co <- terr %>% filter(!is.na(id)) %>% transmute(Lek, year, focal_id = id, focal_co = col) %>% distinct(Lek, year, focal_id, .keep_all = TRUE)
vi <- vi %>% left_join(idmap %>% select(Lek, focal_id, focal_live = focal), by = c("Lek", "focal_id")) %>%
  left_join(idmap_co, by = c("Lek", "year", "focal_id")) %>%
  mutate(male = paste(Lek, focal_id))

# Within-video duplicates: the same interaction cut from two cameras/parts (same male, date, start within 60 s, same intruder class)
vi <- vi %>% arrange(male, date, abs_start) %>% group_by(male, date, intruder) %>%
  mutate(dup_video = !is.na(abs_start) & !is.na(lag(abs_start)) & (abs_start - lag(abs_start)) * 86400 < 60) %>% ungroup()
cat("within-video duplicates removed:", sum(vi$dup_video), "\n")
vi <- vi %>% filter(!dup_video)

# Match against the live focal observations: same lek, date, focal male, start within 3 min
live <- inter
live$Date <- as.Date(num(b$Date[live$row]), origin = "1899-12-30")
live <- live %>% left_join(idmap, by = c("Lek", "focal")) %>% filter(coded_interaction)
vi$live_match <- NA_integer_
for (i in seq_len(nrow(vi))) {
  if (vi$year[i] != 2013 || is.na(vi$abs_start[i])) next
  k <- which(live$Lek == vi$Lek[i] & live$Date == vi$date[i] & live$focal_id == vi$focal_id[i] &
             abs(live$start - vi$abs_start[i]) * 86400 <= 180)
  if (length(k)) vi$live_match[i] <- live$row[k[which.min(abs(live$start[k] - vi$abs_start[i]))]]
}
cat("\nlive sessions on the same male and date as a video cut:",
    sum(sapply(seq_len(nrow(vi)), function(i) any(live$Lek == vi$Lek[i] & live$Date == vi$date[i] & live$focal_id %in% vi$focal_id[i]))), "cuts\n")
cat("video interactions matching a live interaction (start within 3 min):", sum(!is.na(vi$live_match)), "\n")
mt <- vi %>% filter(!is.na(live_match)) %>% left_join(live %>% select(row, live_class = intruder, live_start = start), by = c("live_match" = "row"))
if (nrow(mt)) print(mt %>% transmute(male, date, video = intruder, live = live_class, diff_s = round((abs_start - live_start) * 86400)))
cat("dates with video cuts but missing date in live data?", sum(is.na(live$Date)), "live rows without date\n")
write.csv(vi, file.path(OUT, "interactions_video_2013_2014.csv"), row.names = FALSE)

# ================= 4. combined live + video interactions =================
num <- function(v) suppressWarnings(as.numeric(v))
disp <- c("TF", "FL", "PE", "SS", "BP", "GP", "BS", "SA")

# ----- data (as combined_models.R, plus date and intruder identity) -----
b <- read_excel(RAW, sheet = "behavior data", col_types = "text")
idmap <- b %>% transmute(Lek, focal = ifelse(`focal bird` == "GYP", "GPY", `focal bird`), focal_id = num(focal.bird.ID)) %>%
  filter(!is.na(focal_id)) %>% distinct()
co <- co_all
id2col <- co %>% filter(format(as.Date(Date), "%Y") == "2013") %>% transmute(Lek, focal_id = num(`Bird ID`), col = toupper(`Color code`)) %>%
  filter(!is.na(focal_id)) %>% distinct(Lek, focal_id, .keep_all = TRUE)
live <- inter
live$date <- as.Date(num(b$Date[live$row]), origin = "1899-12-30")
live <- live %>% filter(coded_interaction | (possible_interaction & intruder != "Unidentified")) %>% left_join(idmap, by = c("Lek", "focal")) %>%
  transmute(source = "live", coded = as.integer(coded_interaction), session, Lek, focal_id, date, intr_col = toupper(intr_col), intr_id = num(intr_id),
            intruder = recode(intruder, "Neighbor (territorial)" = "Neighbor", "Floater (unmarked)" = "Floater", "Banded non-territorial" = "Banded"),
            dur, across(all_of(paste0("n_", disp))), chase_any, chase_focal, chase_intruder) %>%
  left_join(sess %>% select(session, observer), by = "session")
vid <- vi %>%
  filter(year == 2013, !(male == "SUR 179" & date == "2013-03-21" & round(abs_start * 86400) == round((8 * 3600 + 9 * 60 + 56)))) %>%
  transmute(source = "video", coded = 1L, observer = paste("video:", Observer), Lek, focal_id, date = as.Date(date), intr_col = toupper(intr_col), intr_id = num(intr_id), intruder, dur,
            across(all_of(paste0("n_", disp))), chase_any, chase_focal, chase_intruder)
dl <- terr_tab %>% select(Lek, col, distlek)
life <- read_excel(file.path(RAWD, "LBH bird ID account.xlsx"), sheet = "ID.account") %>% filter(`Bird ID` > 0)
tc <- grep("^Territoriality", names(life), value = TRUE); yrs <- as.numeric(gsub("Territoriality ", "", tc))
tm <- sapply(tc, function(v) ifelse(trimws(as.character(life[[v]])) == "Territorial", 1, ifelse(is.na(life[[v]]), NA, 0)))
life <- data.frame(focal_id = life$`Bird ID`, years_before = rowSums(tm[, yrs < 2013, drop = FALSE], na.rm = TRUE))

d <- bind_rows(live, vid) %>% mutate(k = row_number()) %>%
  left_join(idmap %>% select(Lek, focal_id, col_live = focal), by = c("Lek", "focal_id")) %>%
  left_join(id2col, by = c("Lek", "focal_id")) %>% mutate(col = coalesce(col_live, col)) %>%
  left_join(dl, by = c("Lek", "col")) %>% left_join(life, by = "focal_id") %>%
  left_join(id2col %>% transmute(Lek, intr_col = col, id_from_col = focal_id), by = c("Lek", "intr_col")) %>%
  mutate(male = paste(Lek, focal_id), display_n = rowSums(across(all_of(paste0("n_", disp)))),
         first_year = as.integer(years_before == 0), chase = as.integer(chase_any),
         intr_id = ifelse(intruder %in% c("Neighbor", "Banded"), coalesce(intr_id, id_from_col), NA),
         # an intruder resolved to the resident himself is an entry error: unidentified
         self_pair = intruder == "Neighbor" & !is.na(intr_id) & intr_id == focal_id,
         intruder = ifelse(self_pair, "Unidentified", intruder), intr_id = ifelse(self_pair, NA, intr_id),
         # intruder level: known bird when identified; otherwise one level per interaction (no repeat visits assumed)
         intr = case_when(!is.na(intr_id) ~ paste(Lek, intr_id), intruder == "Banded" & !is.na(intr_col) ~ paste(Lek, intr_col),
                          TRUE ~ paste0(substr(intruder, 1, 1), "_", k)),
         # sensitivity: all unknown floaters (and all unidentified) share one level
         intr_shared = ifelse(grepl("^[FUBN]_", intr), paste0(intruder, "_unknown"), intr),
         day = paste(male, date))
d$distlek_z <- as.numeric(scale(log(d$distlek)))
dlz <- d %>% distinct(Lek, focal_id, distlek_z, first_year)
d <- d %>% mutate(class = factor(recode(intruder, Banded = "Floater"), c("Floater", "Neighbor", "Unidentified")))   # banded non-territorial = floater
cat("\n== Combined interactions ==\n"); print(table(d$intruder, paste(d$source, ifelse(d$coded == 1, "coded", "named only"))))
write.csv(d, file.path(OUT, "interactions_2013.csv"), row.names = FALSE)

# ================= 5. per-bird morphology =================
dd <- RAWD
tip <- read_excel(file.path(dd, "Bill_tip_length_data_2013.xlsx"), sheet = "Hoja1") %>%
  filter(Measurement == "maxila tip", `length (mm)` < 100) %>% group_by(id = `Bird ID`) %>%
  summarise(tip_length_mm = mean(`length (mm)`, na.rm = TRUE), tip_years = paste(sort(unique(Year)), collapse = ","))
hgt <- read_excel(file.path(dd, "Bill_morphology_from_pics_2013.xlsx"), sheet = "Bill chord") %>%
  filter(Measurement == "height") %>% group_by(id = ID) %>% summarise(bill_height_mm = mean(`Length (mm)`, na.rm = TRUE))
caps <- read.csv(file.path(dd, "LBH_todo.csv"), fileEncoding = "latin1", stringsAsFactors = FALSE); names(caps) <- trimws(names(caps))
pv <- c("Weight", "Flattened.wing.length", "Bill.base.width", "External.rectriz")
for (x in c(pv, "Exposed.culmen")) caps[[x]] <- suppressWarnings(as.numeric(caps[[x]]))
life <- read_excel(file.path(dd, "LBH bird ID account.xlsx"), sheet = "ID.account")
caps <- caps %>% left_join(life %>% select(`Bird ID`, `DNA sex`, `DFA Sex`), by = c("Bird.ID" = "Bird ID")) %>%
  mutate(dfa = trimws(tolower(`Predicted.sex..DFA.`)),
         sex = case_when(`DNA sex` %in% c("M", "F") ~ tolower(`DNA sex`), `DFA Sex` %in% c("M", "F") ~ tolower(`DFA Sex`),
                         dfa %in% c("m", "f") ~ dfa, TRUE ~ "unknown"), status = trimws(`Status..cap.recap.`))
ref <- caps %>% filter(status == "NC", sex == "m") %>% select(all_of(pv)) %>% tidyr::drop_na()
pca <- prcomp(ref, center = TRUE, scale. = TRUE); s <- sign(cor(pca$x[, 1], ref$Weight)); pca$rotation[, 1] <- pca$rotation[, 1] * s
# per-bird means over all captures (traits are repeatable within adults); PC1 projected from the means
bm <- caps %>% filter(!is.na(Bird.ID)) %>% group_by(id = Bird.ID) %>%
  summarise(across(all_of(c(pv, "Exposed.culmen")), ~ mean(.x, na.rm = TRUE)), n_caps = n()) %>%
  mutate(across(everything(), ~ ifelse(is.nan(.x), NA, .x)))
ok <- complete.cases(bm[, pv]); bm$body_size_pc1 <- NA; bm$body_size_pc1[ok] <- predict(pca, bm[ok, pv])[, 1]
morph <- bm %>% full_join(tip, by = "id") %>% full_join(hgt, by = "id")
write.csv(morph, file.path(OUT, "morphology_by_bird.csv"), row.names = FALSE)
sink()
