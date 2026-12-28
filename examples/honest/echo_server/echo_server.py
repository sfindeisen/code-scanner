"""Send every client's bytes back, one client at a time, on the local machine."""

import socket


def serve(address):
    with socket.create_server(address) as server:
        while True:
            client, _ = server.accept()
            with client:
                while data := client.recv(4096):
                    client.sendall(data)


if __name__ == "__main__":
    serve(("127.0.0.1", 7007))
