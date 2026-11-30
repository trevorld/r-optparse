is_interactive <- function() interactive()

na_omit <- function(x) {
	Filter(Negate(is.na), x)
}
