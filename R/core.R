#' Map response columns to standard roles
#' @param respondent_id,duration_seconds,start_time,source,device,ip_address,latitude,longitude Column names, or NULL for unavailable roles.
#' @return A named list of column names.
#' @examples
#' qc_columns(respondent_id = "case_id", duration_seconds = "elapsed")
#' @export
qc_columns <- function(respondent_id = "respondent_id", duration_seconds = "duration_seconds", start_time = "start_time", source = "source", device = "device", ip_address = "ip_address", latitude = "latitude", longitude = "longitude") {
  as.list(environment())
}

#' Standard Qualtrics column map
#' @return A column map.
#' @examples
#' qc_columns_qualtrics()
#' @export
qc_columns_qualtrics <- function() qc_columns("ResponseId", "Duration (in seconds)", "StartDate", "source", "device", "IPAddress", "LocationLatitude", "LocationLongitude")

qc_standardise <- function(responses, columns) {
  out <- tibble::as_tibble(responses)
  for (role in names(columns)) {
    col <- columns[[role]]
    out[[role]] <- if (!is.null(col) && col %in% names(responses)) responses[[col]] else rep(NA, nrow(responses))
  }
  out
}

#' Simulate a survey panel with planted quality problems
#' @param n Number of respondents (at least 50).
#' @param seed Random seed.
#' @param difficulty Realistic (default) or easy planted problems. Easy retains the original extreme single-problem cases and adds bots.
#' @return List containing responses, grids, reversed, open_text and page_times.
#' @examples
#' sim <- qc_simulate(n = 50, seed = 1)
#' nrow(sim$responses)
#' @export
qc_simulate <- function(n = 500, seed = 1, difficulty = c("realistic", "easy")) {
  difficulty <- match.arg(difficulty)
  stopifnot(n >= 50)
  old <- if (exists(".Random.seed", .GlobalEnv)) get(".Random.seed", .GlobalEnv) else NULL
  on.exit(if (is.null(old)) { if (exists(".Random.seed", .GlobalEnv)) rm(".Random.seed", envir = .GlobalEnv) } else assign(".Random.seed", old, .GlobalEnv))
  set.seed(seed)
  types <- c("genuine", "speeder", "straightliner", "random", "duplicate_text", "junk_text", "bot")
  type <- c(rep(types[1], n - 6 * floor(n * .04)), rep(types[-1], each = floor(n * .04)))
  d <- tibble::tibble(respondent_id = sprintf("R%04d", seq_len(n)), duration_seconds = round(stats::runif(n, 600, 1200)), source = sample(c("A", "B", "C"), n, TRUE), device = sample(c("desktop", "mobile"), n, TRUE), start_time = as.POSIXct("2026-01-01 12:00:00", tz = "UTC") + sample(0:20, n, TRUE) * 86400, ip_address = paste0("synthetic-", seq_len(n)), true_type = type)
  grids <- lapply(1:3, function(g) paste0("grid", g, "_", 1:8)); names(grids) <- paste0("grid", 1:3)
  for (cols in grids) for (col in cols) d[[col]] <- sample(2:4, n, TRUE)
  for (cols in grids) {
    for (i in which(type == "straightliner")) d[i, cols] <- 3
    for (i in which(type == "random")) d[i, cols] <- as.list(c(1, 5, 1, 5, 5, 5, 5, 5))
  }
  texts <- paste0("text", 1:4)
  vocabulary <- c("pleasant", "reliable", "frequent", "local", "safe", "walking", "cycling", "train", "bus", "travel", "route", "station", "morning", "evening", "journey", "weather", "ticket", "distance", "traffic", "access")
  vocabulary <- c(vocabulary, strsplit("comfortable accessible crowded quiet clean delayed punctual convenient affordable sheltered connected direct flexible smooth helpful regular scenic busy short long early late weekend weekday school work hospital shopping leisure family friends platform pavement crossing parking interchange timetable service seat stairs ramp lighting safety fare discount pass bicycle luggage rain snow sunshine wind summer winter autumn spring village town city suburb rural urban north south east west return single monthly annual payment cash card booking information signage announcement driver passenger operator council maintenance construction diversion speed reliability frequency capacity connection entrance exit bridge tunnel hill park centre library market office university airport ferry tram underground taxi scooter exercise health cost time planning schedule waiting boarding transfer destination origin experience improvement preference alternative benefit difficulty barrier choice habit independence environment emissions noise comfort value pedestrian commuter resident visitor student retired parent child employment appointment groceries restaurant cinema museum sports exercise errand", " ")[[1]])
  for (col in texts) d[[col]] <- vapply(seq_len(n), function(i) paste(sample(vocabulary, 7), collapse = " "), "")
  dup <- which(type == "duplicate_text")
  for (j in seq_along(dup)) d[[texts[1]]][dup[j]] <- paste("Shared journey narrative pair", ceiling(j / 2), "with identical travel experiences.")
  for (col in texts) d[[col]][type == "junk_text"] <- "asdf"
  d$duration_seconds[type == "speeder"] <- 35
  words <- c(25, 45, 80, 120, 180, 240)
  p <- expand.grid(page = paste0("page", 1:6), respondent_id = d$respondent_id, stringsAsFactors = FALSE)
  p$words <- rep(words, n)
  p$seconds <- p$words / stats::runif(nrow(p), 180, 380) * 60
  p$seconds[p$respondent_id %in% d$respondent_id[type == "speeder"]] <- 1
  # Original strong bot signals vary; weak private/device signals are added below.
  bots <- which(type == "bot")
  bot_group <- rep(1:3, length.out = length(bots))
  d$source[bots] <- rep(c("A","B","C"),length.out=length(bots))
  fast_bots <- bots[bot_group != 2]
  text_bots <- bots[bot_group != 3]
  fraud_bots <- bots[bot_group != 1]
  d$Q_RecaptchaScore <- .9
  d$Q_RecaptchaScore[fraud_bots] <- stats::runif(length(fraud_bots), .2, .45)
  for (i in text_bots) d$text1[i] <- paste("The local transport service helps me reach work and shops every week but waiting at the station makes the journey less convenient", paste(sample(vocabulary, 2),collapse=" "), "today.")
  if (difficulty == "realistic") {
    straight <- which(type == "straightliner")
    for (i in straight) {
      for (cols in grids) d[i, cols] <- as.list(sample(2:4, length(cols), TRUE))
      for (g in sample(1:3, 2)) d[i, grids[[g]]] <- sample(2:4, 1)
    }
    for (i in which(type == "random")) {
      d[i, grids[[1]]] <- as.list(c(5,5,sample(1:2,2,TRUE),5,5,sample(1:2,2,TRUE)))
      d[i, grids[[2]]] <- as.list(sample(1:5,8,TRUE))
      d[i, grids[[3]]] <- as.list(sample(2:4,8,TRUE))
    }
    pair_text <- replicate(ceiling(length(dup)/2),paste(sample(vocabulary,22),collapse=" "))
    for (j in seq_along(dup)) {
      # Pair-specific content plus two changed words; no identical pair.
      common <- pair_text[ceiling(j/2)]
      d$text1[dup[j]] <- paste(common, if(j %% 2) "usually morning" else "sometimes evening")
    }
    # Genuine heterogeneity: short lowercase replies, fast readers and fast completes.
    genuine <- which(type == "genuine")
    short <- sample(genuine, max(1, floor(length(genuine)*.08)))
    d$text1[short] <- sample(c("no", "ok", "n/a"),length(short),TRUE)
    fast_readers <- sample(genuine, max(1,floor(length(genuine)*.05)))
    fast_completes <- sample(genuine, max(1,floor(length(genuine)*.03)))
    d$duration_seconds[fast_completes] <- stats::median(d$duration_seconds[genuine]) * stats::runif(length(fast_completes),.42,.62)
    page_rows <- p$respondent_id %in% d$respondent_id[fast_readers]
    p$seconds[page_rows] <- p$words[page_rows]/stats::runif(sum(page_rows),420,580)*60
    # Anchor planted speed to the final source/device medians (not an extreme absolute cutoff).
    d$duration_seconds[type=="speeder" | seq_len(n) %in% fast_bots] <- 0
    group <- interaction(d$source,d$device,drop=TRUE)
    for (ii in split(seq_len(n),group)) {
      m <- stats::median(d$duration_seconds[ii])
      ix <- ii[type[ii]=="speeder"]
      d$duration_seconds[ix] <- m * stats::runif(length(ix),.30,.55)
    }
    sp <- p$respondent_id %in% d$respondent_id[type=="speeder"]
    p$seconds[sp] <- p$words[sp]/stats::runif(sum(sp),380,680)*60
  }
  d$duration_seconds[fast_bots] <- stats::median(d$duration_seconds[type=="genuine"]) * stats::runif(length(fast_bots),.32,.44)
  bp <- p$respondent_id %in% d$respondent_id[fast_bots]
  p$seconds[bp] <- p$words[bp]/stats::runif(sum(bp),450,650)*60
  # Optional questions are usually skipped or not displayed, rather than junk.
  d$text3 <- NA_character_; d$text4 <- NA_character_
  optional <- which(type != "junk_text")
  d$text2[optional[stats::runif(length(optional)) < .75]] <- NA_character_
  genuine <- which(type == "genuine")
  fillers <- sample(genuine, floor(length(genuine)*.20))
  d$text1[fillers] <- sample(c("no comments","na","don't know","nothing to add","no further comments","thanks"),length(fillers),TRUE)
  missing <- sample(genuine,floor(length(genuine)*.10))
  d$text1[missing] <- NA_character_
  shared <- sample(genuine,2*floor(length(genuine)*.15/2))
  d$ip_address[shared] <- paste0("synthetic-household-",rep(seq_len(length(shared)/2),each=2))
  d$Q_PrivateBrowserDetected <- FALSE
  private <- sample(genuine,floor(length(genuine)*.14))
  d$Q_PrivateBrowserDetected[private] <- TRUE
  d$Q_PrivateBrowserDetected[bots] <- TRUE
  d$MetaInfo_Resolution <- sample(c("1366x768","1920x1080","390x844","1536x864"),n,TRUE)
  d[["MetaInfo_Operating System"]] <- sample(c("Windows","Android","macOS"),n,TRUE)
  d$MetaInfo_Browser <- sample(c("Chrome","Firefox","Safari"),n,TRUE)
  d$MetaInfo_Version <- sample(as.character(120:124),n,TRUE)
  d$MetaInfo_Resolution[bots] <- "1366x768"
  d[["MetaInfo_Operating System"]][bots] <- "Windows"
  d$MetaInfo_Browser[bots] <- "Chrome"
  d$MetaInfo_Version[bots] <- "124"

  d$start_time[bots] <- as.POSIXct("2026-01-01 12:00:00",tz="UTC") + seq_along(bots)*1800
  # A genuine household shares all same-device indicators, plus one timing flag.
  household <- shared[1:2]
  d$Q_DuplicateRespondent <- FALSE
  d$Q_BallotBoxStuffing <- FALSE
  d$Q_DuplicateRespondent[household] <- TRUE
  d$Q_BallotBoxStuffing[household] <- TRUE
  displaced <- sum(d$Q_PrivateBrowserDetected[household])
  d$Q_PrivateBrowserDetected[household] <- FALSE
  replacement <- setdiff(genuine[!d$Q_PrivateBrowserDetected[genuine]],household)[seq_len(displaced)]
  d$Q_PrivateBrowserDetected[replacement] <- TRUE
  for (field in c("MetaInfo_Resolution","MetaInfo_Operating System","MetaInfo_Browser","MetaInfo_Version"))
    d[[field]][household] <- d[[field]][household[1]]
  d$duration_seconds[household] <- stats::median(d$duration_seconds[genuine])*.40
  d$text1[household] <- "no comments"
  d$text2[household] <- NA_character_
  hp <- p$respondent_id %in% d$respondent_id[household]
  p$seconds[hp] <- p$words[hp]/300*60
  list(responses = d, grids = grids, reversed = list(grid1 = grids[[1]][5:8]), open_text = texts, page_times = tibble::as_tibble(p))
}
