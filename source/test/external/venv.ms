makestudio 5

# Is copied to a folder with a virtual environment
input VERSION = ""
result TEXT

python "import sys; print(sys.prefix != sys.base_prefix)"
  version: "%VERSION%"
  result: TEXT
