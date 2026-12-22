# The digest of the values. A definition is a function or a constant that blocks.R
# assigns at its top level. It is drawing code when its name starts with draw_, and
# value code otherwise. The one digest of all values covers all value code, so it
# does not matter how a value function finds a helper.

# The tokens of the definition `name` with the code `code` and the source
# reference `ref` of its assignment. A number counts as its text in the file.
definition_tokens <- function(name, code, ref) {
  if (is_function_code(code)) {
    return(c("function", name, code_tokens(code)))
  }
  return(c(
    "constant",
    name,
    number_tokens(ref),
    code_tokens(code, numbers = FALSE)
  ))
}

# TRUE when `x` is the code function(...).
is_function_code <- function(x) {
  return(is.call(x) && identical(x[[1]], as.name("function")))
}

# The tokens `tokens`, a named list with those of each definition, as one vector.
all_tokens <- function(tokens) {
  return(as.character(unlist(tokens, use.names = FALSE)))
}

# TRUE for each name of `names` that makes a definition of blocks.R drawing code.
is_drawing_name <- function(names) {
  return(grepl("^draw_", names, ignore.case = TRUE))
}

# The names of the value code of the value `shape` of blocks_shape(), in the order
# of the file.
value_definitions <- function(shape) {
  defined <- as.character(names(shape$tokens))
  return(defined[!is_drawing_name(defined)])
}

# The first fault of the value code of `shape`, the value of blocks_shape()
# without another fault, as list(line, problem), or NULL. Value code MUST NOT name
# drawing code, because the digest of the values does not cover it.
drawing_name_fault <- function(shape) {
  own <- value_definitions(shape)
  blocks <- lapply(shape$elements, function(e) {
    return(code_tokens(e$args[["fn"]], numbers = FALSE))
  })
  code <- c(shape$tokens[own], blocks)
  who <- c(
    own,
    paste("the block", encodeString(names(blocks), quote = "\""))
  )
  line <- c(shape$lines[own], shape$block_lines)
  drawing <- setdiff(names(shape$tokens), own)
  for (i in seq_along(code)) {
    named <- names_in_code(drawing, code[[i]])
    if (length(named) > 0) {
      return(list(
        line = line[[i]],
        problem = paste0(
          who[i],
          " makes values and names ",
          named[1],
          ", which is drawing code because its name starts with draw_. A ",
          "change of drawing code does not make the numbers old. Give ",
          named[1],
          " another name"
        )
      ))
    }
  }
  return(NULL)
}

# The names of `names` that the code with the tokens `tokens` holds as a symbol, or
# anywhere in a string, such as "draw_f(x)". A longer name in a string counts too,
# such as "draw_f2" for draw_f, because it is the safe side. The code f(x) <- y names
# the function `f<-`.
names_in_code <- function(names, tokens) {
  text <- token_texts(tokens, "character")
  held <- function(n) {
    called <- sub("<-$", "", n)
    symbols <- vapply(c(n, called), byte_token, character(1), type = "name")
    # The search compares bytes, so it does not depend on the locale.
    in_text <- grepl(called, text, fixed = TRUE, useBytes = TRUE)
    return(any(symbols %in% tokens) || any(in_text))
  }
  return(names[vapply(names, held, logical(1))])
}

# The texts of the tokens `tokens` of byte_token() with the type `type`.
token_texts <- function(tokens, type) {
  start <- paste0(type, " ")
  bytes <- strsplit(sub(start, "", tokens[startsWith(tokens, start)]), " ")
  return(vapply(
    bytes,
    function(b) return(rawToChar(as.raw(strtoi(b, 16L)))),
    character(1)
  ))
}

# The line of each element of `blocks <- list(...)`, which starts at the source
# reference `ref`: that of the name of the element.
block_lines <- function(ref) {
  data <- utils::getParseData(attr(ref, "srcfile"))
  data <- data[order(data$line1, data$col1), , drop = FALSE]
  after <- data$line1 > ref[1] | (data$line1 == ref[1] & data$col1 >= ref[5])
  is_list <- data$token == "SYMBOL_FUNCTION_CALL" & data$text == "list"
  # The parent of the name `list` is its own expression, and that of it the call.
  call <- data$parent[data$id == data$parent[after & is_list][1]]
  is_name <- data$parent == call & data$token %in% c("SYMBOL_SUB", "STR_CONST")
  return(data$line1[is_name])
}
