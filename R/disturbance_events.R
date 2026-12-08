# === Disturbance events per cell ----------------------------------------------------
# One table of every harvest and fire of each 30 m cell (from harvest_history
# and fire_history), and the cell's last event up to a year or its next event
# after a year. The yearly harvest and fire layers already use each cell's most
# recent event; this table is for builders that need to know which kind of
# event it was (regrowth after harvest or fire) or when the next one comes
# (which BC VRI release still describes the stand). Settings under
# landscape: events:.

#' @title Every harvest and fire of each cell
#' @description Combines the harvest and fire histories into one table,
#'   sorted by cell and year. When a cell is burned and harvested in the same
#'   year, the fire comes first and the harvest is its last event. With
#'   `salvage_years`, a harvest within that many years after a fire on the
#'   same cell (0 = the same year only) is marked as salvage logging: the row
#'   is kept, so both the fire and the harvest stay on record, but
#'   [last_event()] and [next_event()] count it as part of the fire.
#' @param harvest data.table. Columns `cell` and `year`: harvest history
#'   (see [canlad_annual_harvest()], [cutblock_cells()]).
#' @param fire data.table. Columns `cell` and `year`: fire history (see [fire_cells()]).
#'   Cell numbers must refer to the same template as `harvest`'s.
#' @param salvage_years integer or NULL. `landscape: events: salvage_years:`;
#'   NULL keeps every harvest as its own event.
#' @return data.table with columns `cell`, `year`, `type` (factor: fire,
#'   harvest) and `salvage` (logical; TRUE for a harvest counted as salvage),
#'   keyed by `cell`, `year` and `type`.
#' @author Julie W. Turner
#' @export
disturbance_events <- function(harvest, fire, salvage_years = NULL) {
  if (!is.null(salvage_years)) {
    if (length(salvage_years) != 1 || is.na(salvage_years) || salvage_years < 0) {
      stop('landscape: events: salvage_years must be null or a number of years (0 or more)')
    }
  }
  types <- c('fire', 'harvest')
  ev <- data.table::rbindlist(list(
    data.table::data.table(cell = fire$cell, year = as.integer(fire$year), type = types[1]),
    data.table::data.table(cell = harvest$cell, year = as.integer(harvest$year), type = types[2])
  ))
  ev <- unique(ev)
  ev[, type := factor(type, levels = types)]
  data.table::setkey(ev, cell, year, type) # fire before harvest in the same year
  ev[, salvage := FALSE]
  if (!is.null(salvage_years) && nrow(ev)) {
    # the cell's latest fire in or before each harvest's year
    fires <- ev[type == 'fire', .(cell, year, fire_year = year)]
    h <- fires[ev[type == 'harvest', .(cell, year)], on = .(cell, year), roll = TRUE]
    s <- h[!is.na(fire_year) & year - fire_year <= salvage_years, .(cell, year)]
    ev[s, on = .(cell, year), salvage := type == 'harvest']
  }
  ev[]
}

#' @title Fires that replaced the stand, confirmed by satellite records
#' @description Keeps the fire outline cells (NBAC, NFDB) that a satellite record also
#'   sees as fire, for the event table of the tree species and forest age layers
#'   (`landscape: events: stand_replacing:`). A fire that no record sees left the stand
#'   standing, so the stand keeps its age and species from before it. By the outline's
#'   year:
#'   * before `check_from`: every outline cell (no record to check it);
#'   * `check_from` to `landsat_from - 1`: where Pre-CanLaD records fire within
#'     `precanlad_within` years of the outline's; with `precanlad_alone`, Pre-CanLaD fire
#'     with no outline within `precanlad_within` years also counts, dated by Pre-CanLaD;
#'   * from `landsat_from`: where CanLaD records wildfire in the outline's year or up to
#'     `canlad_after` years later (a late fire shows in the next summer's image), or NTEMS
#'     records fire within `ntems_within` years. Outlines after both records end are
#'     left out.
#'
#'   `no_outline` fires (see [no_outline_fire_cells()]) are added as they are.
#' @param outline data.table. `cell`, `year`: every outline cell of every fire year from
#'   `check_from` (see [fire_cells()], one year at a time); before it, each cell's last
#'   outline fire is enough.
#' @param canlad,ntems,precanlad data.table or NULL. `cell`, `year` of CanLaD wildfire
#'   (see [canlad_annual_harvest()] with the wildfire code), NTEMS fire (see
#'   [ntems_fire_cells()]) and Pre-CanLaD fire (see [canlad_old_harvest()] with the fire
#'   type), on the same grid as `outline`.
#' @param no_outline data.table or NULL. `cell`, `year` of fires with no outline.
#' @param check_from,landsat_from integer. First outline year checked, and first year
#'   checked by CanLaD and NTEMS instead of Pre-CanLaD.
#' @param canlad_after,ntems_within,precanlad_within integer. Years apart the outline and
#'   the record may be (see above).
#' @param precanlad_alone logical. Count Pre-CanLaD fire with no outline.
#' @return data.table with columns `cell` and `year`, keyed by both.
#' @author Julie W. Turner
#' @export
stand_replacing_fires <- function(
  outline,
  canlad = NULL,
  ntems = NULL,
  precanlad = NULL,
  no_outline = NULL,
  check_from = 1950L,
  landsat_from = 1985L,
  canlad_after = 1L,
  ntems_within = 1L,
  precanlad_within = 1L,
  precanlad_alone = TRUE
) {
  cy <- function(x) {
    if (is.null(x) || !nrow(x)) {
      return(data.table::data.table(cell = numeric(), year = integer()))
    }
    data.table::data.table(cell = as.numeric(x$cell), year = as.integer(x$year))
  }
  ol <- unique(cy(outline))
  # rows of x with a record in y on the same cell, from lo to hi years after x's year
  near <- function(x, y, lo, hi) {
    if (!nrow(x) || !nrow(y)) {
      return(logical(nrow(x)))
    }
    q <- data.table::data.table(cell = x$cell, lo = x$year + lo, hi = x$year + hi)
    q[, i := .I]
    m <- y[q, on = .(cell, year >= lo, year <= hi), nomatch = NULL, mult = 'first']
    seq_len(nrow(x)) %in% m$i
  }
  canlad <- cy(canlad)
  ntems <- cy(ntems)
  precanlad <- cy(precanlad)
  old <- ol[year < check_from]
  pre <- ol[year >= check_from & year < landsat_from]
  pre <- pre[near(pre, precanlad, -precanlad_within, precanlad_within)]
  post <- ol[year >= landsat_from]
  post <- post[
    near(post, canlad, 0L, canlad_after) | near(post, ntems, -ntems_within, ntems_within)
  ]
  alone <- NULL
  if (isTRUE(precanlad_alone)) {
    alone <- precanlad[year >= check_from & year < landsat_from]
    alone <- alone[!near(alone, ol, -precanlad_within, precanlad_within)]
  }
  out <- unique(data.table::rbindlist(list(old, pre, post, alone, cy(no_outline))))
  data.table::setkey(out, cell, year)
  out[]
}

#' @title Each cell's last disturbance up to a year
#' @description The latest event in or before `year` for each cell with one.
#'   A harvest marked as salvage is not an event of its own: the fire before
#'   it is the last event, with `salvaged` TRUE.
#' @param events data.table from [disturbance_events()].
#' @param year integer. One year.
#' @return data.table with columns `cell`, `year` (of the event), `type` and
#'   `salvaged` (logical); cells with no event up to `year` are left out.
#' @author Julie W. Turner
#' @export
last_event <- function(events, year) {
  stopifnot(length(year) == 1)
  yr <- year # (events also has a column called year)
  ev <- events[year <= yr & !salvage]
  ev <- ev[!duplicated(cell, fromLast = TRUE), .(cell, year, type)]
  s <- events[salvage & year <= yr, .(cell, salvage_year = year)][
    !duplicated(cell, fromLast = TRUE)
  ]
  ev[s, on = .(cell), salvage_year := i.salvage_year]
  ev[, salvaged := !is.na(salvage_year) & salvage_year >= year]
  ev[, salvage_year := NULL]
  ev[]
}

#' @title Each cell's next disturbance after a year
#' @description The first event after `year` for each cell with one. A
#'   harvest marked as salvage is part of the fire before it, so it is never
#'   a next event.
#' @inheritParams last_event
#' @return data.table with columns `cell`, `year` (of the event) and `type`;
#'   cells with no event after `year` are left out.
#' @author Julie W. Turner
#' @export
next_event <- function(events, year) {
  stopifnot(length(year) == 1)
  yr <- year
  ev <- events[year > yr & !salvage]
  ev[!duplicated(cell), .(cell, year, type)]
}
