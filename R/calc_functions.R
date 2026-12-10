#' Calculate time interval between detections
#'
#' @param object an \code{\link[ATO]{ATO}}
#'
#' @return an updated \code{\link[ATO]{ATO}}
#'
#' @export
#'
calc_det_interval <- function(object) {
  # BH: split @ det by receivers
  by_receiver <- split(object@det, object@det$receiver)
  recipient1 <- lapply(by_receiver, function(receiver) {
    # BH: take list that is @det split by receiver and split
    # by tag
    # cat(receiver$receiver_serial[1], "\n")
    by_tag <- split(receiver, receiver$transmitter)

    recipient2 <- lapply(by_tag, function(tag) {
      # BH: take split by receiver by tag  and
      # make sure that it is in the correct order
      # cat(" - ", tag$transmitter[1], "\n")
      #
      tag <- tag[order(tag$datetime), ]
      # BH: next take the detectinon time and convert to seconds and add
      # fracitional secions
      tag$datetime_num <- as.numeric(tag$datetime) + tag$frac_second
      # BH: then calcualte the time difference using by taking the ahead
      # detection subtracted by the behind deteciton. Base's `lag()` function
      # does something similar. dplyr has `lag()` which is more strict than
      # base and data.table has `lag()` but I feel like its called something else
      # the first detection has no previous to be matched against
      tag$time_diff <- c(
        NA,
        tag$datetime_num[-1] - tag$datetime_num[-nrow(tag)]
      )
      # HF: The NAs can trip filtering functions though, so give the first
      # detection the same interval as the second. This ensures that
      # both are kept in the event of filtering.
      # BH: so take second value in time_diff and make it the first.
      # dplyr lag() has default argument which allows this to be set...these
      # notes are for me to copare what I know to what is being done. Not
      # suggesting to add dplyr as a depedncy here.
      tag$time_diff[1] <- tag$time_diff[2]

      # make ping rate
      ping_rate <- NA_real_

      # create true false vec if transmitter in det exists in @tag slot
      # and @deploy slot...this results in
      tag_link <- object@tag$transmitter %in% tag$transmitter[1]
      dep_link <- object@dep$transmitter %in% tag$transmitter[1]
      # add ping_rate based on index of tag_link so where does this match...
      # since this is splitting det by rec, then tag, the index should
      # be throughout

      if (any(!is.na(object@tag$ping_rate[tag_link]))) {
        ping_rate <- na.omit(object@tag$ping[tag_link])[1]
      }
      if (any(!is.na(object@dep$transmitter_ping_rate[dep_link]))) {
        ping_rate <- na.omit(object@dep$transmitter_ping_rate[dep])[1]
      }
      # if (any(tag_link)) {
      #   ping_rate <- object@tag$ping_rate[tag_link]
      # }
      # if (any(dep_link)) {
      #   ping_rate <- object@dep$transmitter_ping_rate[dep_link]
      # }
      # when Ping rate is not NA and time diff
      if (!is.na(ping_rate)) {
        tag$ping_dev <- tag$time_diff %% ping_rate
        dev_link <- c(tag$ping_dev > (ping_rate / 2))
        tag$ping_dev[dev_link] <- ping_rate - tag$ping_dev[dev_link]
      } else {
        tag$ping_dev <- NA
      }
      return(tag)
    })
    output <- data.table::rbindlist(recipient2)
    return(output)
  })
  output <- data.table::rbindlist(recipient1)
  class(output) <- class(object@det)
  object@det <- output
  return(object)
}
