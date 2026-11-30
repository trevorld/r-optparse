test_that("rscript_filename() ignores --file= after --args", {
	local_mocked_bindings(
		command_args = function() c("Rscript", "--file=script.R", "--args", "--file=fake.R")
	)
	expect_equal(rscript_filename(), "script.R")
})

test_that("rscript_filename() works with no --args", {
	local_mocked_bindings(
		command_args = function() c("Rscript", "--file=script.R")
	)
	expect_equal(rscript_filename(), "script.R")
})

test_that("rscript_filename() keeps backslashes as is", {
	local_mocked_bindings(
		command_args = function() c("Rscript", "--file=C:\\dir\\script.R")
	)
	expect_equal(rscript_filename(quote = FALSE), "C:\\dir\\script.R")
})

test_that("rscript_filename() quotes according to `quote` and `type`", {
	local_mocked_bindings(
		command_args = function() c("Rscript", "--file=my script.R")
	)
	expect_equal(rscript_filename(type = "sh"), "'my script.R'")
	expect_equal(rscript_filename(quote = TRUE, type = "cmd"), "\"my script.R\"")
	expect_equal(rscript_filename(quote = FALSE), "my script.R")

	local_mocked_bindings(
		command_args = function() c("Rscript", "--file=script.R")
	)
	expect_equal(rscript_filename(), "script.R")
	expect_equal(rscript_filename(quote = TRUE, type = "sh"), "'script.R'")
	expect_snapshot(rscript_filename(quote = "yes"), error = TRUE)

	local_mocked_bindings(
		command_args = function() c("Rscript", "--file=it's caf\xe9.R")
	)
	expect_equal(rscript_filename(quote = TRUE, type = "sh"), "\"it's caf\xe9.R\"")
})

test_that("rscript_filename() default type depends on the shell", {
	local_mocked_bindings(
		command_args = function() c("Rscript", "--file=my script.R"),
		default_shell_type = function() "cmd"
	)
	expect_equal(rscript_filename(), "\"my script.R\"")
	expect_equal(rscript_filename(quote = TRUE), "\"my script.R\"")
})

test_that("rscript_filename() returns NA when no --file=", {
	local_mocked_bindings(
		command_args = function() character(0)
	)
	expect_equal(rscript_filename(), NA_character_)
	expect_equal(rscript_filename(quote = TRUE), NA_character_)
})

test_that("rscript_filename() returns NA when no --file= before --args", {
	local_mocked_bindings(
		command_args = function() c("R", "--args", "--file=boo.r")
	)
	expect_equal(rscript_filename(), NA_character_)
})

test_that("rscript_filename() returns LITTLER_SCRIPT_PATH when set", {
	local_mocked_bindings(
		command_args = function() character(0),
		littler_script_path = function() "script.r"
	)
	expect_equal(rscript_filename(), "script.r")
})

test_that("shell_quote() only quotes unsafe strings", {
	x <- c("dir/script-1.R", "a,b%c.R", "my script.R", "script(1).R", "it's.R", "", NA)
	expect_equal(
		shell_quote(x, type = "sh"),
		c(x[1:2], "'my script.R'", "'script(1).R'", "\"it's.R\"", "''", NA)
	)
	y <- c("=1.R", "a=b.R", "_1=b.R", "./a=b.R", "1=b.R", "dir/a=b.R")
	expect_equal(shell_quote(y, type = "sh"), c("'=1.R'", "'a=b.R'", "'_1=b.R'", y[4:6]))
	expect_equal(shell_quote(y, type = "csh"), shell_quote(y, type = "sh"))
	expect_equal(shell_quote("caf\u00e9.R", type = "sh"), "'caf\u00e9.R'")
	expect_equal(shell_quote("caf\xe9.R", type = "sh"), "'caf\xe9.R'")
	expect_equal(shell_quote("it's caf\xe9.R", type = "sh"), "\"it's caf\xe9.R\"")
	expect_equal(Encoding(shell_quote("my caf\u00e9.R", type = "sh")), "UTF-8")
	expect_equal(shell_quote("caf\u00e9.R", type = "cmd"), "\"caf\u00e9.R\"")
	expect_equal(shell_quote(x, type = "csh"), shell_quote(x, type = "sh"))
	expect_equal(shell_quote("a!b", type = "csh"), "'a!b'")
	expect_equal(shell_quote(character(0)), character(0))
})

test_that("shell_quote() follows the safe characters of cmd types", {
	x <- c("C:\\dir\\script-1.R", "a,b.R", "a=b.R", "50%.R", "my script.R", "")
	expect_equal(
		shell_quote(x, type = "cmd"),
		c(x[1], "\"a,b.R\"", "\"a=b.R\"", x[4], "\"my script.R\"", "\"\"")
	)
	expect_equal(
		shell_quote(x, type = "cmd2"),
		c(x[1:3], "50^%.R", x[5:6])
	)
	expect_equal(shell_quote("@script.R", type = "cmd"), "\"@script.R\"")
	expect_equal(shell_quote("C:\\dir\\script.R", type = "sh"), "'C:\\dir\\script.R'")
})

test_that("shell_quote() default type depends on the shell", {
	x <- "my script.R"
	local_mocked_bindings(default_shell_type = function() "cmd")
	expect_equal(shell_quote(x), shQuote(x, type = "cmd"))
	local_mocked_bindings(default_shell_type = function() "sh")
	expect_equal(shell_quote(x), shQuote(x, type = "sh"))
})

test_that("default_shell_type() detects Unix-like shells on Windows", {
	expect_equal(default_shell_type("unix", "", ""), "sh")
	expect_equal(default_shell_type("windows", "", ""), "cmd")
	expect_equal(default_shell_type("windows", "MINGW64", ""), "sh")
	expect_equal(default_shell_type("windows", "", "/bin/bash"), "sh")
	local_mocked_bindings(os_type = function() "windows")
	expect_equal(default_shell_type(msystem = "", shell = ""), "cmd")
})

test_that("shell_quote() errors on unknown type", {
	expect_snapshot(shell_quote("a b", type = "fish"), error = TRUE)
})

test_that("shell_quote() errors on non-character input", {
	expect_snapshot(shell_quote(factor("my script.R")), error = TRUE)
})
