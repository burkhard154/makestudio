makestudio 5

# Message after an error of a scheduled script, in a chat. The address of the
# webhook is like a password, so it is stored in Windows:
#   ms /secret set error-chat
#   ms /schedule on-error chat.ms
# Without inputs it sends a test: ms chat.ms

description "Reports errors of scheduled scripts in a chat"
input FORMAT = "text"
  description: "text: Slack, Mattermost, Google Chat. card: Teams"
  values: ["text" "card"]
input SCRIPT = "test.ms"
input STATE = "failed"
input MESSAGE = "This is a test"
input LOG = ""
input COMPUTER = ""
secret ADDRESS from "error-chat"
  description: "Address of the webhook"

powershell """
  $title = "$env:MS_SCRIPT on $($env:MS_COMPUTER): $env:MS_STATE"
  if ($env:MS_FORMAT -eq 'card') {
    $body = @{
      type = 'message'
      attachments = @(@{
        contentType = 'application/vnd.microsoft.card.adaptive'
        content = @{
          '$schema' = 'http://adaptivecards.io/schemas/adaptive-card.json'
          type = 'AdaptiveCard'
          version = '1.4'
          body = @(
            @{ type = 'TextBlock'; text = $title; weight = 'Bolder'; wrap = $true }
            @{ type = 'TextBlock'; text = $env:MS_MESSAGE; wrap = $true }
            @{ type = 'TextBlock'; text = "Log: $env:MS_LOG"; wrap = $true; isSubtle = $true }
          )
        }
      })
    }
  }
  else {
    $body = @{ text = "$title`n$env:MS_MESSAGE`nLog: $env:MS_LOG" }
  }
  $body | ConvertTo-Json -Depth 10 -Compress
  """
  inputs: [
    "FORMAT" -> "%FORMAT%"
    "SCRIPT" -> "%SCRIPT%"
    "STATE" -> "%STATE%"
    "MESSAGE" -> "%MESSAGE%"
    "LOG" -> "%LOG%"
    "COMPUTER" -> "%COMPUTER%"
  ]
  result: BODY

http.post "%ADDRESS%"
  body: "%BODY%"
