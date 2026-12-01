# install.packages("collections")

# Data
data <- readLines("2023/inputs/day20_input.txt") |>
  strsplit(split = " -> ")
lhs <- vapply(data, "[[", character(1), 1)
outputs <- vapply(data, "[[", character(1), 2) |>
  strsplit(split = ", ")
types <- substr(lhs, 1, 1)
modules <- substring(lhs, 2, nchar(lhs))
modules[types == "b"] <- "broadcaster"
names(types) <- modules
names(outputs) <- modules

# Part 1
send_pulse <- function(pulse, source, target, modules, types, outputs, status) {
  new_pulse <- 0L
  targets <- outputs[[target]]
  if (length(targets) == 0) {
    return(list())
  }
  if (types[target] == "%") {
    if (pulse == 1L) {
      return(list())
    }
    status[[target]] <- 1L - status[[target]]
    new_pulse <- status[[target]]
  } else if (types[target] == "&") {
    status[[target]][source] <- pulse
    new_pulse <- 1L - 1L * all(status[[target]] == 1)
  }
  lapply(
    targets,
    function(x) list(pulse = new_pulse, source = target, target = x)
  )
}

initialize_status <- function(modules, types, outputs, status) {
  for (i in seq_along(modules)) {
    if (types[i] == "%") {
      status[[modules[i]]] <- 0L
    }
    if (types[i] == "&") {
      is_input <- vapply(
        outputs, 
        function(x) modules[i] %in% x,
        logical(1L)
      )
      inputs <- modules[is_input]
      tmp <- integer(length(inputs))
      names(tmp) <- inputs
      status[[modules[i]]] <- tmp
    }
  }
}

press_button <- function(n, modules, types, outputs) {
  status <- hashtab()
  initialize_status(modules, types, outputs, status)
  pulses <- integer(2L)
  queue <- collections::queue()
  targets <- outputs[["broadcaster"]]
  for (i in seq_len(n)) {
    pulses[1L] <- pulses[1L] + 1L
    for (j in seq_along(targets)) {
      queue$push(list(pulse = 0, source = "broadcaster", target = targets[j]))
    }
    while (queue$size() > 0) {
      item <- queue$pop()
      pulse <- item$pulse
      source <- item$source
      target <- item$target
      pulses[pulse + 1L] <- pulses[pulse + 1L] + 1L
      new_pulses <- send_pulse(
        pulse = pulse,
        source = source,
        target = target,
        modules = modules,
        types = types,
        outputs = outputs,
        status = status
      )
      for (j in seq_along(new_pulses)) {
        queue$push(new_pulses[[j]])
      }
    }
  }
  pulses[1L] * pulses[2L]
}

result1 <- press_button(1000, modules, types, outputs)
result1

# Part 2
