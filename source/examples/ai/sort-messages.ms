makestudio 5
description "Sorts the messages of a folder with an AI, each one only once"

input FOLDER = "messages"
  type: folder
  description: "Folder with text files, one message each"

for each FILE in files("%FOLDER%\*.txt")
  only-new: "%FOLDER%\sorted.done"
  keep-going: true

  # the allowed values can be compared safely, they cannot be anything else
  ai.extract "Sort this message of a customer"
    file: "%FILE%"
    fields: """
      kind: error | question | other
      urgent: yes/no
      summary: text, one sentence
      """
    result: MESSAGE

  # the summary is a text from outside, so it is an input and not a part of
  # the code
  python """
    import csv, os
    with open(os.path.join(os.environ["MS_FOLDER"], "list.csv"), "a", newline="", encoding="utf-8") as f:
      csv.writer(f, delimiter=";").writerow(os.environ[n] for n in ("MS_FILE", "MS_KIND", "MS_URGENT", "MS_SUMMARY"))
    """
    inputs: [
      "FOLDER" -> "%FOLDER%"
      "FILE" -> "%FILE%"
      "KIND" -> "%MESSAGE.kind%"
      "URGENT" -> "%MESSAGE.urgent%"
      "SUMMARY" -> "%MESSAGE.summary%"
    ]
end
