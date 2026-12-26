makestudio 5

# JSON in variables: values, tables, conditions and lists
input MODE = "values"
result TEXT
result TABLE

python """
  import json, os
  data = {
    "RELEASE": {"url": "https://example.com/ä", "draft": False, "pre": True, "none": None,
      "size": 5000000000, "ratio": 10.5, "version": "1.10", "a.b": "point", "Name": 1, "name": 2,
      "files": [{"name": "a.zip", "size": 10}, {"name": "b.zip", "size": 9}], "tags": ["x", "y z"],
      "empty": [], "lines": "one\ntwo", "percent": "%MODE%"},
    "ROWS": [{"name": "A", "max": 10.5, "path": "c:\\x"}, {"name": "B", "max": 9}, {"name": "C", "max": -1.5}],
    "NUMBERS": [10.5, 9, 100], "ONE": {"name": "single"}, "NONE": [], "MIXED": ["one\ntwo", "three", None, True]}
  json.dump(data, open(os.environ["MS_RESULTS"], "w"))
  """
  results: ["RELEASE" -> "RELEASE" "ROWS" -> "ROWS" "NUMBERS" -> "NUMBERS" "ONE" -> "ONE" "NONE" -> "NONE" "MIXED" -> "MIXED"]
set TEXT = ""
set TABLE = ""

if MODE = "values"
  set TABLE = "%ROWS%"
  set RELEASE.own = "own variable"
  set PLAIN = "no json"
  set TEXT = "%RELEASE.url%|%RELEASE.draft%|%RELEASE.pre%|%RELEASE.none%|%RELEASE.size%|%RELEASE.ratio%|%RELEASE.a.b%|%release.Name%|%RELEASE.name%|%RELEASE.URL%|%RELEASE.files.1.name%|%ROWS.0.path%|%RELEASE.files.0%|%RELEASE.own%|%PLAIN.x%|%NOTHING.x%|%RELEASE.percent%"
end

if MODE = "table"
  for each ROW in ROWS
    if ROW.max > 9
      set TEXT = "%TEXT%%ROW.name%=%ROW.max%;"
    end
  end
  for each ROW in RELEASE.files
    set TEXT = "%TEXT%%ROW.name%;"
  end
  for each TAG in RELEASE.tags
    set TEXT = "%TEXT%%TAG%;"
  end
  for each N in NUMBERS
    if N < "10.6"
      set TEXT = "%TEXT%%N%;"
    end
  end
  for each N in ONE
    set TEXT = "%TEXT%%N.name%;"
  end
  for each N in NONE
    set TEXT = "%TEXT%never"
  end
  for each N in RELEASE.empty
    set TEXT = "%TEXT%never"
  end
  for each N in MIXED
    set TEXT = "%TEXT%<%N%>"
  end
end

if MODE = "conditions"
  if RELEASE.pre = true
    set TEXT = "%TEXT%1"
  end
  if RELEASE.draft = true
    set TEXT = "%TEXT%never"
  end
  if RELEASE.ratio > 9
    set TEXT = "%TEXT%2"
  end
  if RELEASE.ratio = "10.50"
    set TEXT = "%TEXT%3"
  end
  if RELEASE.ratio <> "10.5"
    set TEXT = "%TEXT%never"
  end
  if RELEASE.version = "1.1"
    set TEXT = "%TEXT%never"
  end
  if RELEASE.url contains "example"
    set TEXT = "%TEXT%4"
  end
  if RELEASE.version <> "1.1"
    set TEXT = "%TEXT%5"
  end
  if RELEASE.none = ""
    set TEXT = "%TEXT%6"
  end
  if UNKNOWN.name = ""
    set TEXT = "%TEXT%7"
  end
  if RELEASE.ratio <= "10.5"
    set TEXT = "%TEXT%8"
  end
end

if MODE = "lists"
  set COUNT = count(ROWS)
  set ALL = ["%ROWS%" "last"]
  set ROWS += ["%ONE%"]
  for each ROW in ROWS
    set TEXT = "%TEXT%%ROW.name%"
  end
  set COUNT2 = count(ALL)
  set TEXT = "%TEXT% %COUNT% %COUNT2%"
end

if MODE = "exact"
  python """
    import json, os
    json.dump({"DATA": {"big": 9007199254740993, "tags": ["", " a ", "b"], "one": ["[1, 2]"]}}, open(os.environ["MS_RESULTS"], "w"))
    """
    results: ["DATA" -> "DATA"]
  if DATA.big = 9007199254740992
    set TEXT = "never"
  end
  if DATA.big > 9007199254740992
    set TEXT = "bigger"
  end
  for each TAG in DATA.tags
    set TEXT = "%TEXT%<%TAG%>"
  end
  for each TAG in DATA.one
    set TEXT = "%TEXT%<%TAG%>"
  end
  set COUNT = count(DATA.tags)
  set TEXT = "%TEXT%%COUNT%"
end

if MODE = "copy"
  set MAX = "%ROWS.0.max%"
  if MAX > 9
    set TEXT = "%TEXT%1"
  end
  run "_json.ms"
    inputs: ["DATA" -> "%ROWS%"]
    results: ["RATIO" -> "RATIO" "FIRST" -> "FIRST"]
  if MAX > 9
    set TEXT = "%TEXT%2"
  end
  if RATIO > 9
    set TEXT = "%TEXT%3"
  end
  if FIRST.name = "A"
    set TEXT = "%TEXT%4"
  end
end

if MODE = "missing"
  message "%RELEASE.nme%"
end

if MODE = "missing condition"
  if RELEASE.nme = ""
  end
end

if MODE = "missing each"
  for each X in RELEASE.files.7
  end
end

if MODE = "handled"
  try
    set TEXT = "%ROWS.9.name%"
  except
    set TEXT = "%ErrorMessage%"
  end
end

if MODE = "batch"
  batch """
    echo %RELEASE.files.0.name%
    """
    result: TEXT
end
