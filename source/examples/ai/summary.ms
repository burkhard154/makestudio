makestudio 5
description "Summarizes a log file with the AI service of this computer"

input LOGFILE
  type: file
  description: "Text file, for example the log of a build"
result SUMMARY

# Set up a service first: Extra / AI services, or "ms /ai add claude"
ai.ask """
  Summarize this log for the developers in at most five sentences.
  Name the first error and the file in which it happened.
  If there is no error, only write that everything was successful.
  """
  file: "%LOGFILE%"
  result: SUMMARY
