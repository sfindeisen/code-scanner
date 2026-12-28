import subprocess

from setuptools import setup

subprocess.run(["echo", "inert"], check=False)
setup(name="installer-example")
