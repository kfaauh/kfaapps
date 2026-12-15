import os
from pathlib import Path
import runpy
import secrets
import tempfile
from unittest.mock import patch

publish = runpy.run_path("auth/kfa-change-password")["publish"]
with tempfile.TemporaryDirectory() as d:
    path = Path(d) / "credentials"
    path.write_bytes(b"old")
    secret = secrets.token_hex(16)
    digest = b"c2NyeXB0" + b"A" * 120  # format stub only
    def validate(code, password, *args):
        assert password == secret
        if not args:
            return digest
        candidate = Path(args[0])
        assert path.read_bytes() == b"old"
        assert candidate.stat().st_mode & 0o777 == 0o640
        assert candidate.stat().st_size == 166
        assert secret.encode() not in candidate.read_bytes()
        if interrupt:
            raise KeyboardInterrupt
    with patch.dict(publish.__globals__, worker=validate), patch("os.fchown") as owner:
        try:
            publish(Path(d), 42, secret[:9])
            raise AssertionError
        except SystemExit:
            pass
        for interrupt in [True, False]:
            try:
                publish(Path(d), 42, secret)
            except KeyboardInterrupt:
                assert interrupt and path.read_bytes() == b"old"
            assert list(Path(d).iterdir()) == [path]
        owner.assert_called_with(owner.call_args.args[0], 0, 42)
        assert path.read_bytes().endswith(digest + b"\n")
print("OK: staged validation, interruption, mode, owner request and replacement")
