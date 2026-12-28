makestudio 5

# Message after an error of a scheduled script, by e-mail:
#   ms /schedule on-error mail.ms TO=someone@example.com
# The mail server is set in the editor with Extra / Network / Email.
# Without the other inputs it sends a test: ms mail.ms TO=someone@example.com

description "Reports errors of scheduled scripts by e-mail"
input TO
  description: "Address, or several with commas"
input SCRIPT = "test.ms"
input STATE = "failed"
  values: ["failed" "repeated" "recovered"]
input MESSAGE = "This is a test"
input LINE = 0
input LOG = ""
input COMPUTER = ""
input TIME = ""

send-mail "%TO%"
  subject: "Make Studio: %SCRIPT% %STATE%"
  text: """
    Script:   %SCRIPT%
    State:    %STATE%
    Computer: %COMPUTER%
    Start:    %TIME%
    Log:      %LOG%

    Line %LINE%:
    %MESSAGE%
    """
