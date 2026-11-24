lines <- readLines('app.R'); tryCatch({ parse(text = lines); cat('Full file OK -', length(lines), 'lines\n') }, error = function(e) cat('FAILED:', conditionMessage(e), '\n'))
