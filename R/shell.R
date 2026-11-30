#' Get the R script file name
#'
#' `rscript_filename()` returns the file name of the calling script as it was
#' passed to `Rscript` or `littler`.  [OptionParser()] uses it as the
#' default program name.
#'
#' @param quote Whether to quote the file name for a shell.  If `TRUE`
#'     always quote it with [base::shQuote()], if `NA` (the default) only
#'     quote it if needed with [shell_quote()], and if `FALSE` never quote it.
#' @param type The type of shell quoting passed on to [base::shQuote()] or
#'     [shell_quote()].  See [shell_quote()] for the default.
#' @return A string with the file name of the calling script.
#'     If not found (e.g. you are in an interactive session) returns
#'     `NA_character_`.
#' @seealso [shell_quote()]
#' @examples
#' rscript_filename()
#' @export
rscript_filename <- function(quote = NA, type = c("sh", "csh", "cmd", "cmd2")) {
	stopifnot(is.logical(quote), length(quote) == 1L)
	if (missing(type)) {
		type <- default_shell_type()
	}
	type <- match.arg(type)
	args <- command_args()
	args_idx <- match("--args", args)
	if (!is.na(args_idx)) {
		args <- args[seq_len(args_idx - 1L)]
	}
	prog <- sub(
		"^--file=",
		"",
		grep("^--file=", args, value = TRUE, useBytes = TRUE)[1L],
		useBytes = TRUE
	)
	if (is.na(prog)) {
		prog <- littler_script_path()
	}
	if (is.na(prog) || isFALSE(quote)) {
		prog
	} else if (isTRUE(quote)) {
		shquote_bytes(prog, type = type)
	} else {
		shell_quote(prog, type = type)
	}
}

command_args <- function() commandArgs()

littler_script_path <- function() Sys.getenv("LITTLER_SCRIPT_PATH", unset = NA_character_)

#' Quote strings for the shell if needed
#'
#' `shell_quote()` quotes strings with [base::shQuote()] but only if they
#' contain characters that may need quoting when passed to a shell.
#' [rscript_filename()] uses it by default to quote the script file name.
#' It is useful if you set the `prog` argument of [OptionParser()]
#' to a file name that may contain spaces or other special characters.
#'
#' Which strings are left as is depends on `type`:
#'
#' * `"sh"` and `"csh"`: strings that only contain ASCII letters, digits,
#'   and the characters `_`, `@`, `%`, `+`, `:`, `,`, `.`, `/`, and `-`
#'   as well as `=` unless it is the first character or the string starts
#'   with a shell variable assignment (e.g. `a=b.R`).
#' * `"cmd"`: strings that only contain ASCII letters, digits, and the
#'   characters `_`, `%`, `+`, `:`, `.`, `/`, `\`, and `-`.
#'   Quoting does not stop `cmd.exe` from expanding `%`
#'   so there is no benefit to quoting it.
#' * `"cmd2"`: strings that don't contain any of the characters
#'   [base::shQuote()] escapes for this type i.e.
#'   `(`, `)`, `%`, `!`, `^`, `"`, `<`, `>`, `&`, and `|`.
#'
#' Missing values are left as is.  Empty strings are quoted unless `type` is
#' `"cmd2"`.  Each string is quoted independently of the others.
#'
#' @note
#' Quoting aims to make file names safe to copy and paste into an
#' interactive shell but some unusual file names still break (all of them
#' would also break if left unquoted):
#'
#' * `"sh"`: names with both `'` and `!` in `bash` and `zsh` (history
#'   expansion), names with both `'` and a backtick in `fish`, and names
#'   with two consecutive backslashes in `fish` (which collapses them).
#' * `"sh"` and `"csh"`: names with `!` or a newline in `csh` and `tcsh`,
#'   as well as names with both `'` and any of `$`, a backtick, `"`, or `\`
#'   in `csh` and `tcsh` when `type` is `"sh"`.
#' * `"cmd"`: names with `%` in `cmd.exe` (expanded even within double
#'   quotes) and names with `$` or a backtick in PowerShell.
#'
#' The default `type` is also a heuristic: for example `cmd.exe` started
#' from within Git Bash inherits `MSYSTEM` and so gets `"sh"` quoting.
#'
#' @param x A character vector.
#' @param type The type of shell quoting passed on to [base::shQuote()].
#'     The default is `"sh"` unless on Windows in a shell other than Git Bash,
#'     MSYS2, or Cygwin (detected via the `MSYSTEM` and `SHELL` environment
#'     variables) in which case it is `"cmd"`.  Unlike [base::shQuote()] this
#'     means Git Bash, MSYS2, and Cygwin users on Windows get `"sh"` quoting.
#' @return A character vector the same length as `x`.
#' @seealso [base::shQuote()] which always quotes its input and
#'     [rscript_filename()].
#' @examples
#' shell_quote(c("script.R", "my script.R"))
#' shell_quote(c("C:\\dir\\script.R", "C:\\my dir\\script.R"), type = "cmd")
#' @export
shell_quote <- function(x, type = c("sh", "csh", "cmd", "cmd2")) {
	stopifnot(is.character(x))
	if (missing(type)) {
		type <- default_shell_type()
	}
	type <- match.arg(type)
	# "cmd2" is a negated class: strings without the characters `shQuote()` escapes
	safe <- switch(
		type,
		cmd = "^[A-Za-z0-9_%+:./\\\\-]+$",
		cmd2 = "^[^()%!^\"<>&|]*$",
		"^[A-Za-z0-9_@%+:,./-][A-Za-z0-9_@%+=:,./-]*$"
	)
	unsafe <- !is.na(x) & !grepl(safe, x, useBytes = TRUE)
	if (type %in% c("sh", "csh")) {
		# `name=...` is a variable assignment in command position (a leading `=` is
		# already unsafe since zsh and tcsh expand it)
		unsafe <- unsafe | (!is.na(x) & grepl("^[A-Za-z_][A-Za-z0-9_]*=", x, useBytes = TRUE))
	}
	x[unsafe] <- vapply(x[unsafe], shquote_bytes, character(1L), type = type, USE.NAMES = FALSE)
	x
}

# `shQuote()` matches characters so it misquotes strings that are invalid in
# the current encoding; quoting only adds ASCII bytes so we can safely quote
# the raw bytes and then restore the original encoding mark
shquote_bytes <- function(x, type) {
	encoding <- Encoding(x)
	Encoding(x) <- "bytes"
	x <- shQuote(x, type = type)
	Encoding(x) <- encoding
	x
}

os_type <- function() .Platform$OS.type

# Git Bash and MSYS2 set `MSYSTEM` and Cygwin sets `SHELL` but `cmd.exe` and
# PowerShell set neither
default_shell_type <- function(
	os = os_type(),
	msystem = Sys.getenv("MSYSTEM"),
	shell = Sys.getenv("SHELL")
) {
	if (os == "windows" && !nzchar(msystem) && !nzchar(shell)) {
		"cmd"
	} else {
		"sh"
	}
}
