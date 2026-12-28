#' Configures the connection to a NeoIPC DHIS2 server
#'
#' @section Credentials:
#' Without `token`, `username`, and `session_id`, the credentials come from the
#' first of these that is set:
#'
#' 1. the environment variable `NEOIPC_DHIS2_SESSION_ID`, a session id;
#' 2. `NEOIPC_DHIS2_TOKEN`, a personal access token or the path of a file that
#'    holds one;
#' 3. `NEOIPC_DHIS2_USER` with `NEOIPC_DHIS2_PASSWORD`, an account;
#' 4. a username and a password that somebody types.
#'
#' neoipcr asks for a username and a password only where somebody can answer: in
#' an interactive session, and in a script that `Rscript` runs in a terminal.
#' Elsewhere, as in a service, on a build server (where the variable `CI` is
#' set), and while knitr runs, missing credentials are an error. The options
#' `rlib_interactive = FALSE` and `rlang_interactive = FALSE` turn the questions
#' off as well.
#'
#' Where somebody can answer, a token that does not work does not end the call:
#' one that is no token and names no file with one, and one that the server
#' refuses, because it has expired or been deleted, say. A message then says
#' what is wrong with it, and the credentials after it in the list above take
#' its place, or, for the argument `token`, the username and the password that
#' somebody types. For this check the function sends the server one request.
#' Where nobody can answer, it sends none, and a token that the server refuses
#' ends the import instead.
#'
#' What somebody types stands in the returned options alone.
#'
#' @param token The personal access token to use for authentication, or the path
#'  of a file that holds one
#' @param username The username to use for authentication. The password comes
#'  from the environment variable `NEOIPC_DHIS2_PASSWORD`, or an interactive
#'  session asks for it.
#' @param session_id The session id to use for authentication
#' @param scheme The url scheme to use. The default is "https"
#' @param hostname The hostname of the DHIS2 server to connect to (e.g.
#'  "dhis2.example.org"). When omitted (`NULL`), it is taken from the
#'  `NEOIPC_DHIS2_HOST` environment variable — which is what lets
#'  [import_dhis2()] run with no arguments. `neoipcr` does not default to any
#'  deployment's host: with neither the argument nor the environment variable
#'  set, this errors.
#' @param port The TCP port to connect to. The default NULL does not set a port
#'  explicitly.
#' @param path The URL path to connect to. The default is "/api"
#'
#' @export
dhis2_connection_options <- function(
    token, username, session_id, scheme = "https",
    hostname = NULL, port = NULL, path = "/api")
{
  # Treat an explicit NA hostname as unset: nzchar(NA) is TRUE (keepNA = FALSE), so without the is.na() term an
  # NA would slip past this guard and reach httr2::url_build() as an unbranded "No host part in the URL" error
  # instead of the actionable neoipcr abort below.
  if(is.null(hostname) || is.na(hostname) || !nzchar(hostname)) {
    env_host <- Sys.getenv("NEOIPC_DHIS2_HOST", unset = "")
    hostname <- if(nzchar(env_host)) env_host else NULL
  }
  if(is.null(hostname))
    rlang::abort(c(
      gettext("No DHIS2 hostname provided."),
      "i" = gettextf(
        "Pass a %s (e.g. %s), or set the %s environment variable.",
        "`hostname`", "dhis2_connection_options(hostname = \"dhis2.example.org\")",
        "NEOIPC_DHIS2_HOST"),
      "i" = gettext("neoipcr does not default to any deployment's host; the caller supplies it.")),
      class = "neoipcr_missing_hostname")

  if(is.character(port)) port <- as.integer(port)

  ret <- list(
    base_url = httr2::url_build(
      structure(list(scheme = scheme, hostname = hostname, port = port, path = path), class = "httr2_url")))

  ret <- switch(
    rlang::check_exclusive(token, username, session_id, .require = FALSE),
    token = c(ret, token_auth_data(
      ret$base_url, token, "`token`",
      instead = function() typed_auth_data(ret$base_url),
      instead_by = gettext("Please sign in with a username and a password instead."))),
    username = c(ret, list(
      username = username,
      password = get_password(ret$base_url, username_from_env = FALSE))),
    session_id = c(ret, list(session_id = session_id)),
    c(ret, get_auth_data(ret$base_url))
  )

  structure(ret, class = "neoipcr_dhis2_conopt")
}

#' @export
print.neoipcr_dhis2_conopt <- function(x, ...)
{
  parts <- gettextf("Base URL: %s", x$base_url)
  if(!is.null(x$token)) {
    parts <- c(parts, gettextf("Authentication: %s", "Token"))
  } else if(!is.null(x$session_id)) {
    parts <- c(parts, gettextf("Authentication: %s", "Cookie"))
  } else if(!is.null(x$username)) {
    parts <- c(
      parts,
      gettextf("Authentication: %s", "Basic"),
      gettextf("Username: %s", x$username))
  }

  writeLines(parts)
  invisible(x)
}

# Whether a string has the shape of a DHIS2 personal access token, of either
# version:
#   1. version 1, which DHIS2 2.40 and earlier issue: `d2pat_`, 32 ASCII
#      letters or digits, and 10 decimal digits; 48 characters
#      (`ApiTokenServiceImpl.initToken()` at 2.40.12, whose Base64 text has
#      its `-` and `_` replaced with `x`);
#   2. version 2, which DHIS2 2.41 and later issue: `d2p_`, 44 ASCII letters
#      or digits, and 6 more; 54 characters (`ApiTokenType`,
#      `ApiKeyTokenGenerator`, and `Base62` at 2.41.10).
# The checksum, a token's last 10 or 6 characters, is not checked here: DHIS2
# checks it when the token is used, from 2.41 on; 2.40 checks none. Under
# `perl = TRUE` the ranges go by code point, and the anchors `\\A` and `\\z`
# hold the whole string: between `^` and `$`, a pattern accepts a token
# followed by a line break, and the default engine does not know `\\A` and
# `\\z`.
# NEOIPC-COMPAT(dhis2-version-1-token): the version-1 alternative; remove it
# once neoipcr_supported_versions() lists no DHIS2 2.40 release, since 2.41
# and later refuse every version-1 token.
is_token_shape <- function(token)
{
  grepl("\\A(?:d2pat_[A-Za-z0-9]{32}[0-9]{10}|d2p_[A-Za-z0-9]{44}[A-Za-z0-9]{6})\\z",
        token, perl = TRUE)
}

# The token that `token` holds, or that the file it names holds. `source` says
# in the messages where the value came from: the environment variable or the
# argument. The value itself stands in none of them, since it can be a secret
# that was put in the wrong place.
read_token <- function(token, source = "`token`")
{
  if(!rlang::is_string(token))
    abort_unusable_token(gettextf("%s is not a single string.", source))
  if(is_token_shape(token))
    return(token)

  # An error or a warning of these functions would name the path.
  is_folder <- tryCatch(
    suppressWarnings(file.info(token, extra_cols = FALSE)$isdir),
    error = function(cnd) NA)
  if(is.na(is_folder))
    abort_unusable_token(gettextf(
      "%s holds neither a token nor the path of an existing file.", source))
  if(is_folder)
    abort_unusable_token(gettextf(
      "%s holds the path of a folder, not of a file with a token.", source))

  # One byte more than the longest token and its line break take, so that a
  # longer file is told from a token.
  bytes <- tryCatch(
    suppressWarnings(readBin(token, "raw", n = 57L)),
    error = function(cnd) NULL)
  if(is.null(bytes))
    abort_unusable_token(gettextf(
      "The file that %s names cannot be read.", source))
  content <- if(any(bytes == 0L)) "" else rawToChar(bytes)
  content <- sub("\\r?\\n?\\z", "", content, perl = TRUE)
  if(!is_token_shape(content))
    abort_unusable_token(gettextf(
      "The file that %s names holds no token.", source))
  content
}

# Refuses a token by `problem`, a sentence on what is wrong with it. An error
# about a credential holds none of it, so this one has no call and no trace.
abort_unusable_token <- function(
    problem, headline = gettext("Invalid DHIS2 personal access token."))
  rlang::abort(c(
    headline,
    "x" = problem,
    "i" = gettextf(
      "A personal access token begins with %s or %s and is created in the user profile of DHIS2.",
      "`d2p_`", "`d2pat_`")),
    class = "neoipcr_invalid_token", problem = problem,
    call = NULL, trace = rlang::trace_back()[0L, ])

# Why the server refuses `token`, as a sentence, or `NULL` where it does not.
#
# Every supported DHIS2 line answers a token that it refuses alike (2.40.12,
# 2.41.11, 2.42.7.1, and 2.43.3): `Dhis2ApiTokenFilter` hands it to
# `DhisApiTokenAuthenticationEntryPoint`, which sets the header
# `WWW-Authenticate: ApiToken` and has the answer written with the status of
# the error. That is 401 (`ApiTokenErrors.invalidToken()`), and 400 for a
# checksum that does not fit (`ApiTokenErrors.invalidRequest()` in
# `ApiTokenResolver`), which 2.41 and later check first and which no version-1
# token passes there. The reason stands in the message of the answer's body,
# whose wording these lines share but for a full stop.
#
# No connection, a time-out, and any other answer say nothing of the token. The
# import meets them again and reports them itself.
token_refusal <- function(url, token)
{
  resp <- tryCatch(
    dhis2_request(list(base_url = url, token = token)) |>
      httr2::req_url_path_append("me") |>
      httr2::req_url_query(fields = "id") |>
      httr2::req_timeout(10) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform(),
    error = function(cnd) NULL)
  if(is.null(resp)) return(NULL)
  log_dhis2_request(resp, "me")

  status <- httr2::resp_status(resp)
  challenge <- httr2::resp_header(resp, "WWW-Authenticate", default = "")
  bad_checksum <- status == 400L && startsWith(tolower(challenge), "apitoken")
  if(status != 401L && !bad_checksum) return(NULL)

  # NEOIPC-COMPAT(dhis2-version-1-token): see is_token_shape(). With the
  # version-1 alternative this sentence goes too.
  if(bad_checksum && startsWith(token, "d2pat_"))
    return(gettext("DHIS2 2.41 and later no longer accept a token of its version. Create a new one."))
  if(bad_checksum)
    return(gettext("Its checksum does not fit, so at least one of its characters is wrong."))

  message <- tryCatch(
    httr2::resp_body_json(resp)$message, error = function(cnd) NULL)
  says <- function(text)
    rlang::is_string(message) && grepl(text, message, fixed = TRUE)
  if(says("has expired"))
    gettext("It has expired.")
  else if(says("owner"))
    gettext("The account that it belongs to no longer exists.")
  else if(says("does not exist"))
    gettext("The server does not know it. It may have been deleted, or belong to another server.")
  else if(says("2FA"))
    gettext("The account that it belongs to is disabled or locked, or uses two-factor authentication, with which DHIS2 accepts neither a token nor a password here.")
  else if(says("not allowed"))
    gettext("It is restricted to other addresses, referrers, or methods than those of this request.")
  else
    gettext("The server gives no reason.")
}

# The authentication by `token`, or, where the token does not work and somebody
# can answer, by what `instead` gives, a function without arguments, after a
# message that says why. `instead_by` is the last line of that message. Where
# nobody can answer, or nobody turns out to be there, a token that neoipcr
# cannot use ends the call. Whether the server takes one is asked only where
# somebody can answer, and shows at the import's first request elsewhere.
token_auth_data <- function(url, token, source, instead, instead_by)
{
  if(!can_ask())
    return(list(token = read_token(token, source)))

  usable <- tryCatch(
    list(token = read_token(token, source)),
    neoipcr_invalid_token = function(cnd) list(problem = cnd$problem))
  if(is.null(usable$problem)) {
    refusal <- token_refusal(url, usable$token)
    if(is.null(refusal)) return(usable)
    headline <- gettextf(
      "The DHIS2 server at %s refuses the personal access token of %s.", url, source)
    usable$problem <- refusal
  } else
    headline <- gettext("Invalid DHIS2 personal access token.")

  rlang::inform(
    c(headline, "x" = usable$problem, "i" = instead_by),
    class = "neoipcr_token_not_used")
  tryCatch(instead(), neoipcr_no_credentials = function(cnd)
    abort_unusable_token(usable$problem, headline))
}

# Whether somebody can answer a question: in an interactive session, and, where
# `at_terminal` allows it, in a script that Rscript runs in a terminal. A
# question that nobody answers would hold a service or a build for ever, so
# everything that runs unattended counts as a no: knitr, testthat, a build
# server (`CI`, which the common ones set), and a session whose options say so.
can_ask <- function(at_terminal = TRUE)
{
  unattended <- isTRUE(as.logical(getOption("knitr.in.progress"))) ||
    identical(Sys.getenv("TESTTHAT"), "true") ||
    !tolower(Sys.getenv("CI")) %in% c("", "false") ||
    isFALSE(getOption("rlib_interactive")) ||
    isFALSE(getOption("rlang_interactive"))
  !unattended && (interactive() || (at_terminal && in_terminal()))
}

# Whether R reads from a terminal and shows its messages there. The standard
# output says nothing of it, since it often goes to a file or through a pipe.
in_terminal <- function()
  isatty(stdin()) && isatty(stderr()) &&
    (.Platform$OS.type != "windows" || in_signed_in_console())

# Whether R on Windows runs in a console of a signed-in session, for which
# `isatty()` is no proof:
#   1. A service and a scheduled task that needs no signed-in user get a console
#      too when they start R, but nobody sees it. Only a signed-in session has
#      the variable `SESSIONNAME`.
#   2. The null device and a closed input pass for a terminal. A process without
#      a console cannot open it. In one with a console, reading from them ends
#      at once, which `read_terminal_line()` tells from an answer.
in_signed_in_console <- function()
  nzchar(Sys.getenv("SESSIONNAME")) &&
    tryCatch({
      close(file("CONOUT$", "w"))
      TRUE
    }, error = function(cnd) FALSE, warning = function(cnd) FALSE)

# The username that somebody types, "" where they type none, and `NULL` where
# nobody is there.
ask_username <- function(prompt)
  if(interactive()) readline(prompt) else read_terminal_line(prompt)

# The password that somebody types without its showing, `NULL` or "" where
# nobody does. Outside Windows, askpass reads through `readline()`, which
# answers at once in a session that is not interactive.
ask_password <- function(prompt)
{
  if(interactive() || .Platform$OS.type == "windows" ||
     !is.null(getOption("askpass"))) {
    old <- options(rlib_interactive = TRUE)
    on.exit(options(old))
    return(askpass::askpass(prompt))
  }
  on.exit(cat("\n", file = stderr()))
  read_terminal_line(prompt, hidden = TRUE)
}

# One line from the terminal of a session that is not interactive, where
# `readline()` does not wait, or `NULL` where the input ends without one, as it
# does where nobody is there. `hidden` keeps the terminal from showing it, for
# which Windows has askpass. The question goes to the standard error, since the
# standard output can be a file.
read_terminal_line <- function(prompt, hidden = FALSE)
{
  if(.Platform$OS.type == "windows") {
    # The null device passes for a terminal here and would swallow a question
    # on the standard error, so it goes to the console itself.
    cat(prompt, file = "CONOUT$")
    terminal <- file("stdin")
    on.exit(close(terminal))
    line <- readLines(terminal, n = 1L, warn = FALSE)
    return(if(length(line)) line)
  }

  # The shell reads, since R takes a Ctrl+C only once the line has ended.
  cat(prompt, file = stderr())
  command <- "IFS= read -r line && printf '%s\\n' \"$line\""
  if(hidden) command <- paste(
    "trap 'stty echo' EXIT; trap 'exit 130' HUP INT TERM; stty -echo &&", command)
  line <- suppressWarnings(system(command, intern = TRUE))
  if(length(line) && is.null(attr(line, "status"))) line
}

# `username_from_env` says whether the username came from NEOIPC_DHIS2_USER
# rather than from the `username` argument or the prompt, so that the message
# names the environment variable only where it is the source. `may_ask` says
# whether the password can be asked for. A caller whose username was typed just
# now sets it, since somebody is there.
get_password <- function(url, username_from_env, may_ask = can_ask(at_terminal = FALSE))
{
  pw <- Sys.getenv("NEOIPC_DHIS2_PASSWORD", unset = NA)
  if(!is.na(pw)) return(pw)

  if(!may_ask) rlang::abort(c(
    gettext("No password found"),
    "i" = if(username_from_env)
      gettextf("%s is set but %s is not.", "NEOIPC_DHIS2_USER", "NEOIPC_DHIS2_PASSWORD")
    else
      gettextf("A username was given, but %s is not set.", "NEOIPC_DHIS2_PASSWORD"),
    "i" = gettextf(
      "Set the %s environment variable, or use a personal access token (%s) instead.",
      "NEOIPC_DHIS2_PASSWORD", "NEOIPC_DHIS2_TOKEN"),
    "i" = gettext("Interactive password prompting is only available in interactive R sessions.")))

  pw <- ask_password(gettextf("Please enter your password for %s: ", url))

  if(is.null(pw) || !nzchar(pw)) rlang::abort(c(
    gettext("No password provided"),
    "i" = gettext("Please provide username and password, a personal access token, or a session ID to authenticate to DHIS2.")))

  pw
}

get_auth_data <- function(url)
{
  env_session_id <- Sys.getenv("NEOIPC_DHIS2_SESSION_ID", unset = NA)
  if(!is.na(env_session_id) && nzchar(env_session_id))
    return(list(session_id = env_session_id))

  env_user <- Sys.getenv("NEOIPC_DHIS2_USER")
  env_token <- Sys.getenv("NEOIPC_DHIS2_TOKEN", unset = NA)
  if(!is.na(env_token) && nzchar(env_token))
    return(token_auth_data(
      url, env_token, "NEOIPC_DHIS2_TOKEN",
      instead = function() user_auth_data(url, env_user),
      instead_by = if(nzchar(env_user))
        gettextf("The account of %s is used instead.", "NEOIPC_DHIS2_USER")
      else
        gettext("Please sign in with a username and a password instead.")))

  user_auth_data(url, env_user)
}

# The authentication by the account that NEOIPC_DHIS2_USER names, `env_user`, or,
# where it names none, by a username and a password that somebody types.
user_auth_data <- function(url, env_user)
{
  if(nzchar(env_user))
    return(list(username = env_user, password = get_password(url, username_from_env = TRUE)))

  if(!can_ask()) abort_no_credentials()
  typed_auth_data(url)
}

abort_no_credentials <- function()
  rlang::abort(c(
    gettext("No authentication credentials found"),
    "i" = gettextf(
      "Set the %s, %s, or %s environment variable.",
      "NEOIPC_DHIS2_TOKEN", "NEOIPC_DHIS2_SESSION_ID", "NEOIPC_DHIS2_USER"),
    "i" = gettext("neoipcr asks for a username and a password only in an interactive R session or in a terminal.")),
    class = "neoipcr_no_credentials")

# The authentication by a username and a password that somebody types.
typed_auth_data <- function(url)
{
  user <- ask_username(gettextf("Please enter your username for %s: ", url))

  if(is.null(user)) abort_no_credentials()
  if(!nzchar(user)) rlang::abort(c(
    gettext("No username provided"),
    "i" = gettext("Please provide username and password, a personal access token, or a session ID to authenticate to DHIS2.")))

  list(username = user,
       password = get_password(url, username_from_env = FALSE, may_ask = TRUE))
}
