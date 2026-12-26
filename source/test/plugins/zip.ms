makestudio 5

input DIR
zip.tree "%DIR%\test.zip" files: ["%DIR%\files\*.*"]
unzip "%DIR%\test.zip" to: ["%DIR%\out"]
