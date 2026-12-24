## Submission

This is a new package. It is the 'shiny' companion of 'pointcoral' (>= 0.3.0),
by the same maintainer, which must be on CRAN first.

## Notes for the reviewer

- The app is only started by `open_studio()`, and its example runs only in
  interactive sessions.
- A list of at most six recent project folders is stored under
  `tools::R_user_dir("pointcoralstudio", "data")`, only in interactive use.
- Tests write only to the session's temporary folder.
