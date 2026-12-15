from pathlib import Path
import re

protected = set("bivirkninger compliance graviditet lister lmforbrug lmgrupper lmgrupper2".split())
seen = set()
for app in Path(".").glob("*/app.R"):
    code = app.read_text()
    if app.parent.name in protected:
        seen.add(app.parent.name)
        assert code.count('source("../auth/kfa.R"') == 1, app
        assert code.count("kfa_server(server)") == 1 and "secure_app(" in code, app
        assert "secure_server(" not in code and "check_credentials(" not in code, app
        assert "function(input, output, session, auth)" in code, app
        assert not (app.parent / "www").exists(), app
    else:
        assert "kfa_server(" not in code and "secure_app(" not in code, app
    assert not re.search(r'KFA_BIVIRKNINGER_PASSWORD|c2NyeXB0[A-Za-z0-9+/]{120}|password\s*=\s*["\x27]', code), app
assert seen == protected
collector = Path("data-scripts/fetch_data2.R").read_text()
assert 'pw    <- Sys.getenv("MEDPRIS_PASSWORD")' in collector
assert 'email <- Sys.getenv("MEDPRIS_EMAIL")' in collector
assert "name %in% get_excel_files()" in Path("statistik/app.R").read_text()
print("OK: seven protected apps, public apps, collector and download guard")
