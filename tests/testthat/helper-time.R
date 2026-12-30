# seconds per call of a function, the best of 3

# The clock of Windows has steps of about 0.016 seconds, so a single fast call can take "0" seconds there and a ratio of two times
# is infinite. The function is therefore repeated until it has run for at least 0.2 seconds, and the time is divided by the number of calls

seconds_per_call = function(fun, at_least = 0.2) {

  once = function() {

    n = 1
    repeat {
      s = system.time(for (i in seq_len(n)) fun())[['elapsed']]
      if (s >= at_least) return(s / n)
      n = n * max(2, min(10, ceiling(at_least / max(s, 0.001))))
    }
  }

  min(once(), once(), once())
}
