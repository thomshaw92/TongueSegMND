"""The rating server only answers its own page."""

from __future__ import annotations

import http.client
import sys
import threading
from functools import partial
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import qc_serve


@pytest.fixture
def server(tmp_path: Path):
    store = qc_serve.RatingsStore(tmp_path / "r.csv")
    handler = partial(qc_serve.QCRequestHandler, store=store, directory=str(tmp_path))
    httpd, port = qc_serve._bind(handler, "127.0.0.1", 18765)
    threading.Thread(target=httpd.serve_forever, daemon=True).start()
    yield port, store.path
    httpd.shutdown()
    httpd.server_close()


def _post(port, body, ctype, host=None):
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    headers = {"Content-Type": ctype}
    if host:
        headers["Host"] = host
    c.request("POST", "/api/save", body=body, headers=headers)
    return c.getresponse().status


def test_save_needs_text_csv_and_the_local_host(server) -> None:
    port, csv = server
    assert _post(port, "scan_id\nA\n", "text/plain") == 415
    assert _post(port, "scan_id\nA\n", "text/csv", host="evil.example") == 403
    assert _post(port, "scan_id\nA\n", "text/csv", host=f"evil.example:{port}") == 403
    assert not csv.exists()
    assert _post(port, "scan_id\nA\n", "text/csv;charset=utf-8") == 200
    assert _post(port, "scan_id\nB\n", "text/csv", host=f"localhost:{port}") == 200
    assert csv.read_text() == "scan_id\nB\n"
    c = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    c.request("GET", "/api/load", headers={"Host": "rebind.example"})
    assert c.getresponse().status == 403
