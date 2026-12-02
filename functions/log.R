

log_info = function(fmt,
                ...){
  # Output an INFO message
  # @param fmt string, possibly a [sprintf()] format
  # @param ... one or more strings used if `fmt` is a [sprintf()] format, otherwise
  # ignored
  if (!grepl("%", fmt, fixed = TRUE)){
    s = fmt
  } else {
    s = sprintf(fmt, ...)
  }
  now = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  cat(sprintf("[%s] INFO %s", now, s), "\n")
}

log_warn = function(cfg,
                fmt,
                ...){
  # Output an WARN message
  # @param fmt string, possibly a [sprintf()] format
  # @param ... one or more strings used if `fmt` is a [sprintf()] format, otherwise
  # ignored
  if (!grepl("%", fmt, fixed = TRUE)){
    s = fmt
  } else {
    s = sprintf(fmt, ...)
  }
  now = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  cat(sprintf("[%s] WARN %s", now, s), "\n")
}

log_error = function(cfg,
                fmt,
                ...){
  # Output an ERROR message
  # @param fmt string, possibly a [sprintf()] format
  # @param ... one or more strings used if `fmt` is a [sprintf()] format, otherwise
  # ignored
  if (!grepl("%", fmt, fixed = TRUE)){
    s = fmt
  } else {
    s = sprintf(fmt, ...)
  }
  now = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  cat(sprintf("[%s] ERROR %s", now, s), "\n")
}
