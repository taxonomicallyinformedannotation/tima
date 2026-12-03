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


def test_find_lib_path_missing_and_main_exit_code(
    demo_mod, tmp_path: Path
) -> None:
    (tmp_path / "src").mkdir()
    with pytest.raises(FileNotFoundError, match="No compiled shared library"):
        demo_mod.find_lib_path(tmp_path)

    assert demo_mod.main(root=tmp_path) == 1


def test_find_lib_path_prefers_existing_shared_lib(
    demo_mod, tmp_path: Path
) -> None:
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
