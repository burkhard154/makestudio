makestudio 5

# The virtual environment is created while the script is running
result TEXT

python "import venv; venv.create('.venv', with_pip=False)"
python "import sys; print(sys.prefix != sys.base_prefix)"
  result: TEXT
