"""Print the current temperature, as told by one fixed service."""

import json
import urllib.request

URL = "https://weather.example.com/v1/current"


def temperature():
    with urllib.request.urlopen(URL, timeout=10) as response:
        return json.load(response)["temperature"]


if __name__ == "__main__":
    print(temperature())
