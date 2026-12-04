"""Unit tests for inst/python/gnps_portable_demo.py."""

from __future__ import annotations

import importlib
import sys
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
INST_PYTHON = REPO_ROOT / "inst" / "python"


@pytest.fixture()
def demo_mod(monkeypatch: pytest.MonkeyPatch):
    if str(INST_PYTHON) not in sys.path:
        monkeypatch.syspath_prepend(str(INST_PYTHON))
    sys.modules.pop("gnps_portable_demo", None)
    return importlib.import_module("gnps_portable_demo")


def test_find_lib_path_missing_and_main_exit_code(demo_mod, tmp_path: Path) -> None:
    (tmp_path / "src").mkdir()
    with pytest.raises(FileNotFoundError, match="No compiled shared library"):
        demo_mod.find_lib_path(tmp_path)

    assert demo_mod.main(root=tmp_path) == 1


def test_find_lib_path_prefers_existing_shared_lib(demo_mod, tmp_path: Path) -> None:
    src = tmp_path / "src"
    src.mkdir()
    lib = src / "gnps.so"
    lib.write_bytes(b"")
    assert demo_mod.find_lib_path(tmp_path) == lib


def test_run_demo_with_mocked_ctypes_library(
    demo_mod, monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    src = tmp_path / "src"
    src.mkdir()
    (src / "tima.so").write_bytes(b"")

    freed: list[object] = []

    class _FakeLib:
        def gnps_chain_dp_core_api(
            self, _xmz, _xint, _nx, _ymz, _yint, _ny, _xp, _yp, _tol, _ppm, out_ptr
        ) -> int:
            del out_ptr
            return 0

        def gnps_aligned_core_api(self, _xmz, _xint, _ymz, _yint, _n, out_ptr) -> int:
            del out_ptr
            return 0

        def gnps_join_core_api(
            self, _xmz, _nx, _ymz, _ny, _xp, _yp, _tol, _ppm, out_ptr
        ) -> int:
            del out_ptr
            return 0

        def gnps_free_ptr(self, ptr) -> None:
            freed.append(ptr)

    monkeypatch.setattr(demo_mod, "load_lib", lambda _path: _FakeLib())

    res, aligned, pairs = demo_mod.run_demo(root=tmp_path)
    assert res.matches == 0
    assert aligned.matches == 0
    assert pairs == []
    assert len(freed) == 2
    assert demo_mod.main(root=tmp_path) == 0


def test_load_lib_configures_ctypes_signatures(
    demo_mod, monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    import ctypes
    import types

    fake_cdll = types.SimpleNamespace(
        gnps_chain_dp_core_api=types.SimpleNamespace(),
        gnps_aligned_core_api=types.SimpleNamespace(),
        gnps_join_core_api=types.SimpleNamespace(),
        gnps_free_ptr=types.SimpleNamespace(),
    )
    monkeypatch.setattr(ctypes, "CDLL", lambda _p: fake_cdll)
    lib = demo_mod.load_lib(tmp_path / "gnps.so")
    assert lib is fake_cdll
    assert len(lib.gnps_chain_dp_core_api.argtypes) == 11
    assert lib.gnps_chain_dp_core_api.restype is ctypes.c_int
    assert len(lib.gnps_aligned_core_api.argtypes) == 6
    assert len(lib.gnps_join_core_api.argtypes) == 9
    assert lib.gnps_free_ptr.restype is None


def test_run_demo_populates_pairs_and_surfaces_nonzero_rc(
    demo_mod, monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    import ctypes

    src = tmp_path / "src"
    src.mkdir()
    (src / "tima.so").write_bytes(b"")

    x_buf = (ctypes.c_int * 2)(0, 1)
    y_buf = (ctypes.c_int * 2)(0, -1)
    x_addr = ctypes.addressof(x_buf)
    y_addr = ctypes.addressof(y_buf)

    class _ConfigurableLib:
        def __init__(self, fail_on: str | None = None) -> None:
            self.fail_on = fail_on
            self.freed: list[object] = []

        def gnps_chain_dp_core_api(self, *_args) -> int:
            return 2 if self.fail_on == "chain" else 0

        def gnps_aligned_core_api(self, *_args) -> int:
            return 3 if self.fail_on == "aligned" else 0

        def gnps_join_core_api(
            self, _xmz, _nx, _ymz, _ny, _xp, _yp, _tol, _ppm, out_ptr
        ) -> int:
            if self.fail_on == "join":
                return 4
            out_struct = ctypes.cast(
                out_ptr, ctypes.POINTER(demo_mod.GnpsJoinResult)
            ).contents
            out_struct.x_idx = x_addr
            out_struct.y_idx = y_addr
            out_struct.n_rows = 2
            return 0

        def gnps_free_ptr(self, ptr) -> None:
            self.freed.append(ptr)

    ok_lib = _ConfigurableLib()
    monkeypatch.setattr(demo_mod, "load_lib", lambda _path: ok_lib)
    _res, _aligned, pairs = demo_mod.run_demo(root=tmp_path)
    assert pairs == [(0, 0), (1, -1)]
    assert ok_lib.freed == [x_addr, y_addr]

    for stage, expected_rc in [
        ("chain", "rc=2"),
        ("aligned", "rc=3"),
        ("join", "rc=4"),
    ]:
        monkeypatch.setattr(
            demo_mod, "load_lib", lambda _path, s=stage: _ConfigurableLib(s)
        )
        with pytest.raises(RuntimeError, match=expected_rc):
            demo_mod.run_demo(root=tmp_path)
