"""Experiment only: the TLS record sizes public registries send for one real file each."""
import collections, json, re, socket, ssl, time, urllib.parse, urllib.request

def body_pieces(url):
    u = urllib.parse.urlparse(url)
    ctx = ssl.create_default_context()
    ctx.set_alpn_protocols(["http/1.1"])
    with ctx.wrap_socket(socket.create_connection((u.hostname, 443), 20), server_hostname=u.hostname) as s:
        s.sendall(f"GET {u.path} HTTP/1.1\r\nHost: {u.hostname}\r\nUser-Agent: ecluse-bench\r\nAccept: */*\r\nConnection: close\r\n\r\n".encode())
        head, sizes = b"", []
        while True:
            piece = s.recv(65536)  # at most one record's plaintext
            if not piece:
                break
            if b"\r\n\r\n" not in head:
                head += piece
                if b"\r\n\r\n" in head:
                    sizes.append(len(head.split(b"\r\n\r\n", 1)[1]))
                continue
            sizes.append(len(piece))
        return head.split(b"\r\n", 1)[0].decode(), s.version(), sizes

def pypi(name):
    page = json.load(urllib.request.urlopen(urllib.request.Request(f"https://pypi.org/simple/{name}/", headers={"Accept": "application/vnd.pypi.simple.v1+json"})))
    return [f["url"] for f in page["files"] if f["filename"].endswith(".whl")][-1]

urls = {
    "npm react-dom": "https://registry.npmjs.org/react-dom/-/react-dom-18.3.1.tgz",
    "npm lodash": "https://registry.npmjs.org/lodash/-/lodash-4.17.21.tgz",
    "npm typescript": "https://registry.npmjs.org/typescript/-/typescript-5.4.5.tgz",
    "pypi numpy": pypi("numpy"),
    "pypi pip": pypi("pip"),
    "cargo syn": "https://static.crates.io/crates/syn/syn-2.0.60.crate",
    "cargo libc": "https://static.crates.io/crates/libc/libc-0.2.153.crate",
    "gem rails": "https://rubygems.org/gems/activerecord-7.1.3.gem",
    "s3 object": "https://noaa-ghcn-pds.s3.amazonaws.com/ghcnd-stations.txt",
}
for name, url in urls.items():
    try:
        status, version, sizes = body_pieces(url)
        total = sum(sizes)
        big = sum(1 for n in sizes if n > 8160)
        # The sends the shipped pump makes: a piece over 8160 bytes goes alone, smaller ones share a 16 KiB buffer.
        sends, held = 1, 0
        for n in sizes[1:]:
            if n > 8160:
                sends += 1 + (held > 0); held = 0
            else:
                sends += (held + n) // 16384; held = (held + n) % 16384
        sends += held > 0
        print(f"@@RECORDS {name} | {status} {version} bytes {total} pieces {len(sizes)} mean {total // max(1, len(sizes))} over8160 {big} sends_now {sends} sends_64k {1 + -(-(total - sizes[0]) // 65536)} common {collections.Counter(sizes).most_common(4)}")
    except Exception as e:
        print(f"@@RECORDS {name} | failed {e!r}")
    time.sleep(1)
