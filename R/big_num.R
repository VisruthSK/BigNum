#' Read-only S7 property
#'
#' @param class An S7 class specification.
#' @returns An S7 property definition.
#' @noRd
readonly <- function(class) {
  new_property(
    class = class,
    getter = function(self, name) prop(self, name)
  )
}

is_nonnegative_integer <- function(x) {
  length(x) == 1L && is.finite(x) && x >= 0 && x == floor(x)
}

# define a stub for the `node` class since a `node`
# contains a reference (`@nxt`) to another `node`
node_stub <- new_external_class("BigNum", "node")
#' Linked-list node
#'
#' An environment-backed node with a read-only numeric value and a mutable
#' link to the next node.
#'
#' @param VALUE Numeric value to store (read-only).
#' @param nxt Next `node`, or `NULL`.
#' @returns A `node` object.
#' @examples
#' x <- node(3, node(2))
#' x@nxt@VALUE
#' @export
node := new_class(
  parent = class_environment,
  properties = list(
    VALUE = readonly(class_numeric),
    nxt = NULL | node_stub
  ),
  constructor = function(VALUE, nxt = NULL) {
    new_object(
      new.env(parent = emptyenv()),
      VALUE = VALUE,
      nxt = nxt
    )
  }
)

#' Mutable linked list
#'
#' An environment-backed S7 linked list data structure.
#'
#' @param nodes A list of `node` objects in traversal order.
#' @prop head First node, or `NULL` (read-only).
#' @prop tail Last node, or `NULL` (read-only).
#' @prop length Number of nodes (read-only).
#' @returns A `linked_list` object.
#' @examples
#' x <- linked_list(list(node(1), node(2)))
#' print(x)
#' @export
linked_list := new_class(
  # S7 1.0.0 added experimental support for
  # environment semantics, which offer a very
  # nice way to have a mutable struct.
  parent = class_environment,
  properties = list(
    head = readonly(NULL | node),
    tail = readonly(NULL | node),
    length = readonly(class_integer)
  ),
  constructor = function(nodes = list()) {
    if (!all(vapply(nodes, S7_inherits, logical(1), class = node))) {
      stop("All elements must be <node> instances")
    }
    n <- length(nodes)

    if (n > 1) {
      for (i in seq_len(n - 1)) {
        nodes[[i]]@nxt <- nodes[[i + 1]]
      }
    }

    new_object(
      new.env(parent = emptyenv()),
      head = if (n) nodes[[1]] else NULL,
      tail = if (n) nodes[[n]] else NULL,
      length = n
    )
  }
)

#' Arbitrary-precision non-negative integer
#'
#' A `linked_list` subclass with the least significant digit first:
#' `123` is stored as `3 -> 2 -> 1`.
#'
#' @param num_str Decimal digits as a string or numeric value.
#' @returns A `big_num` object.
#' @examples
#' x <- big_num("1234")
#' print(x)
#' @export
big_num := new_class(
  # a `big_num` object is also a `linked_list` object
  # which means it has all the same properties and methods
  parent = linked_list,
  constructor = function(num_str = "") {
    # store a number backwards internally for maths:
    # 1234 is stored as "4" -> "3" -> "2" -> "1" -> NA
    num_str <- format(num_str, scientific = FALSE, trim = TRUE)
    digits <- suppressWarnings(as.integer(strsplit(num_str[1L], "")[[1L]]))
    if (length(num_str) != 1L || anyNA(digits)) {
      stop("`num_str` must be a non-negative integer or a string of digits")
    }
    new_object(
      linked_list(
        lapply(
          rev(digits),
          node
        )
      )
    )
  }
)

#' Test whether a big number is even
#'
#' `is_even()` is an S7 generic to check if a number is even.
#'
#' @param x An object to test.
#' @param ... Arguments passed to methods.
#' @returns `TRUE` if even; otherwise `FALSE`.
#' @examples
#' is_even(big_num("102"))
#' is_even(big_num("103"))
#' @export
is_even := new_generic("x")
#' @rdname is_even
method(is_even, big_num) <- function(x) {
  is.null(x@head) || x@head@VALUE %% 2 == 0
}
#' @rdname is_even
method(is_even, class_numeric) <- function(x) x %% 2 == 0

#' Insert a node in place
#'
#' @param x A `linked_list` to modify.
#' @param values A `node` to insert.
#' @param at_start Whether to prepend rather than append.
#' @returns `x`, invisibly.
#' @noRd
.insert_node <- function(x, values, at_start) {
  if (!is.null(values@nxt) || identical(values, x@tail)) {
    stop("Node is already linked")
  }

  if (is.null(x@head)) {
    attr(x, "head") <- values
    attr(x, "tail") <- values
  } else if (at_start) {
    values@nxt <- x@head
    attr(x, "head") <- values
  } else {
    tail <- x@tail
    tail@nxt <- values
    attr(x, "tail") <- values
  }

  attr(x, "length") <- x@length + 1L

  invisible(x)
}

#' Append a node
#'
#' `append_node()` is an S7 generic that dispatches on both arguments. Its
#' `(linked_list, node)` method changes the list in place.
#'
#' @param x A `linked_list` to modify.
#' @param values A `node` to append.
#' @param ... Arguments passed to methods.
#' @returns `x`, invisibly.
#' @examples
#' x <- linked_list(list(node(1)))
#' append_node(x, node(2))
#' print(x)
#' @export
append_node := new_generic(c("x", "values"))
#' @rdname append_node
method(append_node, list(linked_list, node)) <- function(x, values, ...) {
  .insert_node(x, values, FALSE)
}

#' Prepend a node
#'
#' `prepend()` is an S7 generic that dispatches on both arguments. Its
#' `(linked_list, node)` method changes the list in place.
#'
#' @param x A `linked_list` to modify.
#' @param values A `node` to prepend.
#' @param ... Arguments passed to methods.
#' @returns `x`, invisibly.
#' @examples
#' x <- linked_list(list(node(2)))
#' prepend(x, node(1))
#' print(x)
#' @export
prepend := new_generic(c("x", "values"))
#' @rdname prepend
method(prepend, list(linked_list, node)) <- function(x, values, ...) {
  .insert_node(x, values, TRUE)
}

#' Print linked lists and big numbers
#'
#' The [base::print()] methods display linked lists in traversal order,
#' ending in `NA`, and `big_num` objects in decimal order.
#'
#' @param x A `linked_list` or `big_num`.
#' @param ... Unused.
#' @returns `x`, invisibly.
#' @rdname big_num-print
#' @examples
#' print(linked_list(list(node(1), node(2))))
#' print(big_num("1234"))
method(print, linked_list) <- function(x, ...) {
  current <- x@head
  while (S7_inherits(current)) {
    cat(current@VALUE, "-> ")
    current <- current@nxt
  }
  cat("NA\n")

  invisible(x)
}
#' @rdname big_num-print
method(print, big_num) <- function(x, ...) {
  len <- x@length

  if (len == 0) {
    cat("0\n")
    return(invisible(x))
  }

  stack <- character(len)
  current <- x@head

  for (i in len:1) {
    stack[i] <- current@VALUE
    current <- current@nxt
  }

  string <- paste0(stack, collapse = "")
  cat(string, "\n")

  invisible(x)
}

#' Add one digit column
#'
#' @param node1,node2 Nodes containing digits to add.
#' @param carry Incoming carry.
#' @param sum A `big_num` accumulator, modified in place.
#' @returns Outgoing carry.
#' @noRd
add_helper <- function(node1, node2, carry, sum) {
  digit <- node1@VALUE + node2@VALUE + carry
  carry <- digit %/% 10
  digit <- digit %% 10
  append_node(sum, node(as.numeric(digit)))

  carry
}

# S7 supports multiple dispatch, so here we define addition
# for a, b when both are `big_num` objects, or only one is.
#' Add big numbers
#'
#' [base::Arithmetic] `+` methods support two `big_num` objects or one
#' `big_num` and one numeric operand, in either order.
#'
#' @param e1,e2 Two `big_num` objects, or a `big_num` and a numeric value.
#' @returns A new `big_num` containing the sum.
#' @rdname big_num-addition
#' @examples
#' big_num("999") + big_num("1")
#' big_num("100") + 23
#' 23 + big_num("100")
method(`+`, list(big_num, big_num)) <- function(e1, e2) {
  sum <- big_num()
  node1 <- e1@head
  node2 <- e2@head
  carry <- 0

  while (S7_inherits(node1) && S7_inherits(node2)) {
    carry <- add_helper(node1, node2, carry, sum)
    node1 <- node1@nxt
    node2 <- node2@nxt
  }
  while (S7_inherits(node1)) {
    carry <- add_helper(node1, node(0), carry, sum)
    node1 <- node1@nxt
  }
  while (S7_inherits(node2)) {
    carry <- add_helper(node2, node(0), carry, sum)
    node2 <- node2@nxt
  }
  if (carry > 0) {
    append_node(sum, node(as.integer(carry)))
  }

  .remove_leading_zeros(sum)
}
#' @rdname big_num-addition
method(`+`, list(big_num, class_numeric)) <- function(e1, e2) {
  e1 + big_num(e2)
}
#' @rdname big_num-addition
method(`+`, list(class_numeric, big_num)) <- function(e1, e2) {
  big_num(e1) + e2
}

#' Remove leading zeros in place
#'
#' @param bn A `big_num` to normalize.
#' @returns `bn`, modified in place.
#' @noRd
.remove_leading_zeros <- function(bn) {
  if (is.null(bn@head)) {
    append_node(bn, node(0))
    return(bn)
  }

  current <- bn@head
  last_nonzero <- NULL
  last_index <- 0L
  index <- 0L

  while (!is.null(current)) {
    index <- index + 1L

    if (current@VALUE != 0) {
      last_nonzero <- current
      last_index <- index
    }

    current <- current@nxt
  }

  if (is.null(last_nonzero)) {
    first <- bn@head
    first@nxt <- NULL

    attr(bn, "tail") <- first
    attr(bn, "length") <- 1L
  } else {
    last_nonzero@nxt <- NULL

    attr(bn, "tail") <- last_nonzero
    attr(bn, "length") <- last_index
  }

  bn
}

#' Multiply big numbers
#'
#' [base::Arithmetic] `*` methods support two `big_num` objects or one
#' `big_num` and one numeric operand, in either order.
#'
#' @param e1,e2 Two `big_num` objects, or a `big_num` and a numeric value.
#' @returns A new `big_num` containing the product.
#' @rdname big_num-multiplication
#' @examples
#' big_num("148") * big_num("997")
#' big_num("12") * 3
#' 3 * big_num("12")
method(`*`, list(big_num, big_num)) <- function(e1, e2) {
  product <- big_num("0")
  node2 <- e2@head
  shift2 <- 0

  while (!is.null(node2)) {
    node1 <- e1@head
    shift1 <- 0

    while (!is.null(node1)) {
      digit_product <- node1@VALUE * node2@VALUE
      temp <- big_num(as.character(digit_product))

      for (i in seq_len(shift1 + shift2)) {
        prepend(temp, node(0))
      }

      product <- product + temp

      node1 <- node1@nxt
      shift1 <- shift1 + 1
    }

    node2 <- node2@nxt
    shift2 <- shift2 + 1
  }

  .remove_leading_zeros(product)
}
#' @rdname big_num-multiplication
method(`*`, list(big_num, class_numeric)) <- function(e1, e2) {
  e1 * big_num(e2)
}
#' @rdname big_num-multiplication
method(`*`, list(class_numeric, big_num)) <- function(e1, e2) {
  big_num(e1) * e2
}

#' Raise a big number to a power
#'
#' The [base::Arithmetic] `^` method uses exponentiation by squaring.
#'
#' @param e1 A `big_num` base.
#' @param e2 A non-negative integer-valued numeric exponent.
#' @returns A new `big_num`.
#' @rdname big_num-exponentiation
#' @examples
#' big_num("11") ^ 5
#' big_num("2") ^ 0
method(`^`, list(big_num, class_numeric)) <- function(e1, e2) {
  if (!is_nonnegative_integer(e2)) {
    stop("Exponent must be a non-negative integer")
  }

  result <- big_num("1")
  base <- e1
  n <- e2

  while (n > 0) {
    if (n %% 2 == 1) {
      result <- result * base
    }

    n <- n %/% 2

    if (n > 0) {
      base <- base * base
    }
  }

  result
}

#' Compare linked lists and big numbers
#'
#' [base::Comparison] `==` methods compare linked lists node by node.
#' For `big_num`, leading zeros are ignored and inputs are not modified.
#' Numeric operands are also supported.
#'
#' @param e1,e2 Two `linked_list` objects, two `big_num` objects, or a
#'   `big_num` and a numeric value.
#' @returns A single logical value.
#' @rdname big_num-equality
#' @examples
#' big_num("00123") == big_num("123")
#' big_num("123") == 123
#' big_num("123") == big_num("124")
method(`==`, list(linked_list, linked_list)) <- function(e1, e2) {
  len <- e1@length
  if (len != e2@length) {
    return(FALSE)
  }
  node1 <- e1@head
  node2 <- e2@head
  for (i in seq_len(len)) {
    if (node1@VALUE != node2@VALUE) {
      return(FALSE)
    }
    node1 <- node1@nxt
    node2 <- node2@nxt
  }
  TRUE
}
#' @rdname big_num-equality
method(`==`, list(big_num, big_num)) <- function(e1, e2) {
  node1 <- e1@head
  node2 <- e2@head
  while (!is.null(node1) && !is.null(node2)) {
    if (node1@VALUE != node2@VALUE) {
      return(FALSE)
    }
    node1 <- node1@nxt
    node2 <- node2@nxt
  }
  while (!is.null(node1)) {
    if (node1@VALUE != 0) {
      return(FALSE)
    }
    node1 <- node1@nxt
  }
  while (!is.null(node2)) {
    if (node2@VALUE != 0) {
      return(FALSE)
    }
    node2 <- node2@nxt
  }
  TRUE
}
#' @rdname big_num-equality
method(`==`, list(big_num, class_numeric)) <- function(e1, e2) {
  is_nonnegative_integer(e2) && e1 == big_num(e2)
}
#' @rdname big_num-equality
method(`==`, list(class_numeric, big_num)) <- function(e1, e2) {
  is_nonnegative_integer(e1) && big_num(e1) == e2
}
