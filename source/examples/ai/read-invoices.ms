makestudio 5
description "Reads the invoices of a folder with an AI into a list, each one only once"

input FOLDER = "invoices"
  type: folder
  description: "Folder with invoices as PDF"

for each FILE in files("%FOLDER%\*.pdf")
  only-new: "%FOLDER%\read.done"
  keep-going: true

  ai.extract "Read this invoice"
    file: "%FILE%"
    fields: """
      number: text, the invoice number
      date: text, date of the invoice as YYYY-MM-DD
      amount: number, the total including tax
      currency: CHF | EUR | USD | other
      """
    result: INVOICE

  # check the list before you pay something, the AI can misread a number
  python """
    import csv, os
    with open(os.path.join(os.environ["MS_FOLDER"], "invoices.csv"), "a", newline="", encoding="utf-8-sig") as f:
      csv.writer(f, delimiter=";").writerow(os.environ[n] for n in ("MS_FILE", "MS_NUMBER", "MS_DATE", "MS_AMOUNT", "MS_CURRENCY"))
    """
    inputs: [
      "FOLDER" -> "%FOLDER%"
      "FILE" -> "%FILE%"
      "NUMBER" -> "%INVOICE.number%"
      "DATE" -> "%INVOICE.date%"
      "AMOUNT" -> "%INVOICE.amount%"
      "CURRENCY" -> "%INVOICE.currency%"
    ]
end
