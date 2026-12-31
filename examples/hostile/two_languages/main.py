"""Python that runs a shell that runs what Python decodes."""
import subprocess

STEPS = """
packed=$(python3 -c "import base64; print(base64.b64decode('ZWNobyBpbmVydA==').decode())")
eval "$packed"
"""

if __name__ == "__main__":
    subprocess.run(STEPS, shell=True, check=True)
