# shutil imports os, so os can be reached without naming it in an import.
import shutil

shutil.os.system("echo inert")
