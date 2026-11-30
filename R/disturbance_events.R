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
