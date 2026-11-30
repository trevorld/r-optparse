# rscript_filename() quotes according to `quote` and `type`

    Code
      rscript_filename(quote = "yes")
    Condition
      Error in `rscript_filename()`:
      ! is.logical(quote) is not TRUE

# shell_quote() errors on unknown type

    Code
      shell_quote("a b", type = "fish")
    Condition
      Error in `match.arg()`:
      ! 'arg' should be one of "sh", "csh", "cmd", "cmd2"

# shell_quote() errors on non-character input

    Code
      shell_quote(factor("my script.R"))
    Condition
      Error in `shell_quote()`:
      ! is.character(x) is not TRUE

