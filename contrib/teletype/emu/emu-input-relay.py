#!/usr/bin/env python3
"""Forward private localhost TCP input to phoneclient's Unix socket."""

import selectors
import socket
import sys
import time


def relay(left, right, delay):
    selector = selectors.DefaultSelector()
    for source, target in ((left, right), (right, left)):
        source.setblocking(False)
        selector.register(source, selectors.EVENT_READ, target)
    while selector.get_map():
        for key, _ in selector.select():
            data = key.fileobj.recv(65536)
            if not data:
                return
            if delay:
                time.sleep(delay)
            key.data.sendall(data)


def main():
    port, path = int(sys.argv[1]), sys.argv[2]
    delay = float(sys.argv[3]) / 1000 if len(sys.argv) > 3 else 0
    with socket.create_server(("127.0.0.1", port)) as listener:
        while True:
            client, _ = listener.accept()
            with client, socket.socket(socket.AF_UNIX) as upstream:
                upstream.connect(path)
                relay(client, upstream, delay)


if __name__ == "__main__":
    main()
