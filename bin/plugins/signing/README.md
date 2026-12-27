# signing

Signs files and checks signatures.

```
signing.sign "%SETUPFILE%"
  certificate: "My Company"
  description: "My Program"
  result: THUMBPRINT

signing.verify "%SETUPFILE%"
  signer: "My Company GmbH"
```

## signing.sign

Needs `signtool.exe` from the Windows SDK (component "Windows SDK Signing Tools") and the internet for the timestamp.

| Certificate | How |
|---|---|
| In Windows, on a token or in a cloud with a Windows driver | `certificate:` with a part of the name or the thumbprint. Without it, the only certificate for code signing is used |
| In a file | `pfx: "company.pfx"`. Store the password once with `ms /secret set signing`, or name another one with `password: "name"` |

- If there are several versions of the same certificate, the one which is valid the longest is used.
- A certificate file is added to the certificates of the user while the file is signed, and removed again. `signtool` would need the password in its command line, where other programs can see it.
- An existing signature is replaced.
- If the timestamp server does not answer, it is tried three times. After that the command fails and the file has a signature without a timestamp. `timestamp-url: ""` signs without one.
- A token can ask for its PIN in a window. The command waits for it.

## signing.verify

Fails if the file is not signed, was changed, or if Windows does not trust the certificate. `signer:` is the complete name or the thumbprint of the expected certificate. The results are `NAME`, `THUMBPRINT` and `TIMESTAMP`.
