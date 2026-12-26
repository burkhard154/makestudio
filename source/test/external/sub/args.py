import json, os, sys
json.dump({"ARGS": "|".join(sys.argv[1:]) + "|" + os.environ["MS_A"]}, open(os.environ["MS_RESULTS"], "w"))
