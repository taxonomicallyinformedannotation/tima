"""Unit tests for inst/python/process_smiles.py."""

from __future__ import annotations

import csv
import gzip
import importlib
import importlib.util
import sys
import types
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
INST_PYTHON = REPO_ROOT / "inst" / "python"


def _has_real_rdkit() -> bool:
    return (
        importlib.util.find_spec("rdkit") is not None
        and importlib.util.find_spec("chembl_structure_pipeline") is not None
    )


HAS_REAL_RDKIT = _has_real_rdkit()


@pytest.fixture()
def process_smiles_mod(monkeypatch: pytest.MonkeyPatch):
    """Import process_smiles using real RDKit when available, else a minimal stub."""
    if str(INST_PYTHON) not in sys.path:
        monkeypatch.syspath_prepend(str(INST_PYTHON))

    if HAS_REAL_RDKIT:
        sys.modules.pop("process_smiles", None)
        return importlib.import_module("process_smiles")

    # Minimal offline stub so validation/CLI tests still run without RDKit.
    class _FakeMol:
        def __init__(self, smiles: str) -> None:
            self.smiles = smiles

    class _FakeSupplier:
        def __init__(self, path: str, nameColumn: int = -1) -> None:
            del nameColumn
            raw = Path(path).read_text(encoding="utf-8").splitlines()
            # Match RDKit SmilesMolSupplier: title line, blank lines, comments
            self._rows = [
                line for line in raw[1:] if line.strip() and not line.startswith("#")
            ]

        def __iter__(self):
            for row in self._rows:
                tok = row.strip().split()[0]
                if (
                    "INVALID" in tok
                    or "NOT_A_VALID" in tok
                    or ("\t" in row and "BAD" in row)
                ):
                    yield None
                else:
                    yield _FakeMol(tok)

        def GetItemText(self, idx: int) -> str:
            return self._rows[idx]

    rdkit_pkg = types.ModuleType("rdkit")
    rd_base = types.ModuleType("rdkit.rdBase")
    rd_base.DisableLog = lambda _tag: None
    rd_chem = types.ModuleType("rdkit.Chem")
    rd_chem.Mol = lambda m: _FakeMol(m.smiles)
    rd_chem.MolToInchiKey = lambda m: f"FAKE-{abs(hash(m.smiles)) % 10**10:010d}-N"
    rd_chem.MolToSmiles = lambda m: m.smiles
    rd_chem.RemoveStereochemistry = lambda m: setattr(
        m, "smiles", m.smiles.replace("@", "")
    )
    rd_chem.SmilesMolSupplier = _FakeSupplier
    rd_desc = types.ModuleType("rdkit.Chem.rdMolDescriptors")
    rd_desc.CalcCrippenDescriptors = lambda _m: (1.5, 0.0)
    rd_desc.CalcExactMolWt = lambda _m: 46.04186
    rd_desc.CalcMolFormula = lambda _m, separateIsotopes=True: "C2H6O"

    chembl_pkg = types.ModuleType("chembl_structure_pipeline")
    std_mod = types.ModuleType("chembl_structure_pipeline.standardizer")
    std_mod.standardize_mol = lambda m: m

    for name, mod in {
        "rdkit": rdkit_pkg,
        "rdkit.rdBase": rd_base,
        "rdkit.Chem": rd_chem,
        "rdkit.Chem.rdMolDescriptors": rd_desc,
        "chembl_structure_pipeline": chembl_pkg,
        "chembl_structure_pipeline.standardizer": std_mod,
    }.items():
        monkeypatch.setitem(sys.modules, name, mod)

    sys.modules.pop("process_smiles", None)
    return importlib.import_module("process_smiles")


def test_validation_helpers(process_smiles_mod, tmp_path: Path) -> None:
    missing = tmp_path / "does_not_exist.smi"
    with pytest.raises(process_smiles_mod.FileValidationError):
        process_smiles_mod.validate_input_file(str(missing))

    with pytest.raises(process_smiles_mod.FileValidationError):
        process_smiles_mod.validate_input_file(str(tmp_path))

    with pytest.raises(process_smiles_mod.FileValidationError):
        process_smiles_mod.validate_output_file("")

    with pytest.raises(process_smiles_mod.FileValidationError):
        process_smiles_mod.validate_output_file(str(tmp_path))

    out_path = tmp_path / "nested" / "out.csv"
    assert process_smiles_mod.validate_output_file(str(out_path)) == out_path
    assert out_path.parent.is_dir()

    with pytest.raises(ValueError, match="num_workers"):
        process_smiles_mod.validate_processing_params(0, 10, 10)
    with pytest.raises(ValueError, match="batch_size"):
        process_smiles_mod.validate_processing_params(1, 0, 10)
    with pytest.raises(ValueError, match="progress_interval"):
        process_smiles_mod.validate_processing_params(1, 10, 0)


def test_process_smiles_valid_salts_and_malformed(
    process_smiles_mod, tmp_path: Path
) -> None:
    smi_file = tmp_path / "inputs.smi"
    smi_file.write_text(
        "smiles\nCCO\nC[C@H](O)C(=O)O\nCC(=O)O.[Na+]\nNOT_A_VALID_SMILES\nc1ccccc1\n",
        encoding="utf-8",
    )
    out_gz = tmp_path / "out.csv.gz"

    count = process_smiles_mod.process_smiles(
        str(smi_file),
        str(out_gz),
        num_workers=2,
        batch_size=2,
        progress_interval=2,
    )
    assert count == 4

    with gzip.open(out_gz, "rt", encoding="utf-8", newline="") as fh:
        rows = list(csv.DictReader(fh))

    assert len(rows) == 4
    assert [r["structure_smiles_initial"] for r in rows] == [
        "CCO",
        "C[C@H](O)C(=O)O",
        "CC(=O)O.[Na+]",
        "c1ccccc1",
    ]
    if HAS_REAL_RDKIT:
        assert rows[0]["structure_molecular_formula"] == "C2H6O"
        assert rows[1]["structure_smiles_no_stereo"] == "CC(O)C(=O)O"
        assert len(rows[2]["structure_inchikey"]) == 27
        assert "[Na+]" in rows[2]["structure_smiles"]


def test_process_smiles_missing_value_marker_does_not_shift_rows(
    process_smiles_mod, tmp_path: Path
) -> None:
    smi_file = tmp_path / "inputs.smi"
    smi_file.write_text("smiles\nCCO\n#N/A\nCCN\nCCC\n", encoding="utf-8")
    out = tmp_path / "out.csv"
    process_smiles_mod.process_smiles(str(smi_file), str(out))
    with out.open("r", encoding="utf-8", newline="") as fh:
        rows = list(csv.DictReader(fh))
    assert [r["structure_smiles_initial"] for r in rows] == ["CCO", "CCN", "CCC"]
    assert [r["structure_smiles"] for r in rows] == ["CCO", "CCN", "CCC"]


def test_process_smiles_empty_and_malformed_tsv(
    process_smiles_mod, tmp_path: Path
) -> None:
    empty_smi = tmp_path / "empty.smi"
    empty_smi.write_text("", encoding="utf-8")
    empty_out = tmp_path / "empty.csv"

    assert process_smiles_mod.process_smiles(str(empty_smi), str(empty_out)) == 0
    with empty_out.open("r", encoding="utf-8", newline="") as fh:
        rows = list(csv.reader(fh))
    assert rows == [process_smiles_mod.OUTPUT_COLUMNS]

    header_only = tmp_path / "header_only.smi"
    header_only.write_text("smiles\n", encoding="utf-8")
    header_out = tmp_path / "header_only.csv"
    assert process_smiles_mod.process_smiles(str(header_only), str(header_out)) == 0

    malformed_tsv = tmp_path / "bad.tsv"
    malformed_tsv.write_text(
        "col1\tcol2\tcol3\nINVALID_SMILES\tBAD\t123\n", encoding="utf-8"
    )
    bad_out = tmp_path / "bad.csv"
    count = process_smiles_mod.process_smiles(str(malformed_tsv), str(bad_out))
    assert count == 0


def test_process_molecule_handles_none_and_standardizer_error(
    process_smiles_mod, monkeypatch: pytest.MonkeyPatch
) -> None:
    assert process_smiles_mod.process_molecule(None, "CCO") is None

    def _boom(_mol):
        raise RuntimeError("standardizer crash")

    monkeypatch.setattr(process_smiles_mod.standardizer, "standardize_mol", _boom)
    assert process_smiles_mod.process_molecule(object(), "CCO") is None


def test_cli_main_exit_codes(process_smiles_mod, tmp_path: Path) -> None:
    smi_file = tmp_path / "cli.smi"
    smi_file.write_text("smiles\nCCO\n", encoding="utf-8")
    out_csv = tmp_path / "cli.csv"

    assert process_smiles_mod.main(["-v", str(smi_file), str(out_csv)]) == 0
    assert out_csv.is_file()

    missing = tmp_path / "missing.smi"
    assert process_smiles_mod.main([str(missing), str(out_csv)]) == 1


def test_process_smiles_additional_error_and_logging_branches(
    process_smiles_mod, monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    import logging
    import os

    # MillisecondFormatter without explicit datefmt
    fmt = process_smiles_mod.MillisecondFormatter()
    rec = logging.LogRecord("t", logging.INFO, "", 1, "hi", (), None)
    assert "." in fmt.formatTime(rec, datefmt=None)

    # _resolve_log_level_from_env with unknown/non-string values
    monkeypatch.setenv("TIMA_LOG_LEVEL", "TRACE")
    assert process_smiles_mod._resolve_log_level_from_env() == logging.DEBUG
    monkeypatch.setenv("TIMA_LOG_LEVEL", "UNKNOWN_LVL")
    assert (
        process_smiles_mod._resolve_log_level_from_env(logging.WARNING)
        == logging.WARNING
    )

    # Permission validation failures via os.access mock
    f_in = tmp_path / "ro.smi"
    f_in.write_text("smiles\nCCO\n", encoding="utf-8")
    monkeypatch.setattr(os, "access", lambda _p, _m: False)
    with pytest.raises(process_smiles_mod.FileValidationError, match="not readable"):
        process_smiles_mod.validate_input_file(str(f_in))
    with pytest.raises(process_smiles_mod.FileValidationError, match="not writable"):
        process_smiles_mod.validate_output_file(str(tmp_path / "out.csv"))
    monkeypatch.undo()

    # standardize_mol returning None yields None and triggers batch_failed warning
    monkeypatch.setattr(
        process_smiles_mod.standardizer, "standardize_mol", lambda _m: None
    )
    assert process_smiles_mod.process_molecule(object(), "CCO") is None

    out_fail = tmp_path / "fail_batch.csv"
    assert process_smiles_mod.process_smiles(str(f_in), str(out_fail)) == 0

    # SmilesMolSupplier init failure and unexpected RuntimeError during iteration
    def _bad_supplier(*_args, **_kwargs):
        raise OSError("cannot open")

    monkeypatch.setattr(process_smiles_mod, "SmilesMolSupplier", _bad_supplier)
    with pytest.raises(
        process_smiles_mod.SmilesProcessingError, match="Failed to load"
    ):
        process_smiles_mod.process_smiles(str(f_in), str(tmp_path / "x.csv"))

    class _BoomIter:
        def __iter__(self):
            raise RuntimeError("corrupt record")

    monkeypatch.setattr(
        process_smiles_mod, "SmilesMolSupplier", lambda *_a, **_kw: _BoomIter()
    )
    with pytest.raises(
        process_smiles_mod.SmilesProcessingError, match="Failed while reading"
    ):
        process_smiles_mod.process_smiles(str(f_in), str(tmp_path / "y.csv"))

    # RDKit raises RuntimeError("ran out of lines") on empty/header-only files
    class _RanOutIter:
        def __iter__(self):
            raise RuntimeError("ran out of lines")

    monkeypatch.setattr(
        process_smiles_mod, "SmilesMolSupplier", lambda *_a, **_kw: _RanOutIter()
    )
    ran_out_csv = tmp_path / "ran_out.csv"
    assert process_smiles_mod.process_smiles(str(f_in), str(ran_out_csv)) == 0
    with ran_out_csv.open("r", encoding="utf-8", newline="") as fh:
        assert list(csv.reader(fh)) == [process_smiles_mod.OUTPUT_COLUMNS]


def test_process_smiles_mutation_boundaries(
    process_smiles_mod, monkeypatch: pytest.MonkeyPatch, tmp_path: Path, caplog
) -> None:
    # Whitespace-only output path must still be rejected
    with pytest.raises(process_smiles_mod.FileValidationError, match="non-empty"):
        process_smiles_mod.validate_output_file("   ")

    # Existing regular output file path must be accepted (only directories rejected)
    existing_out = tmp_path / "already_exists.csv"
    existing_out.write_text("old\n", encoding="utf-8")
    assert process_smiles_mod.validate_output_file(str(existing_out)) == existing_out

    # Minimum valid boundary values (1) for num_workers, batch_size, progress_interval
    assert process_smiles_mod.validate_processing_params(1, 1, 1) == (1, 1, 1)

    # None standardized molecule returns None cleanly without warning
    monkeypatch.setattr(process_smiles_mod, "Mol", lambda m: m)
    monkeypatch.setattr(
        process_smiles_mod.standardizer, "standardize_mol", lambda _m: None
    )
    with caplog.at_level("WARNING", logger=process_smiles_mod.logger.name):
        assert process_smiles_mod.process_molecule(object(), "CCO") is None
    assert not [r for r in caplog.records if r.levelname == "WARNING"]
    monkeypatch.undo()

    # Supplier yielding None + valid molecules with batch_size=1 never forwards None to process_batch
    seen_batches: list[list[object]] = []
    orig_process_batch = process_smiles_mod.process_batch

    def _spy_process_batch(executor, batch, smiles_list, *args, **kwargs):
        seen_batches.append(list(batch))
        return orig_process_batch(executor, batch, smiles_list, *args, **kwargs)

    class _MixedSupplier:
        def __iter__(self):
            return iter([None, "CCO", "c1ccccc1"])

        @staticmethod
        def GetItemText(_i):
            return ""

    if HAS_REAL_RDKIT:
        smi_file = tmp_path / "mixed.smi"
        smi_file.write_text("smiles\nINVALID\nCCO\nc1ccccc1\n", encoding="utf-8")
        out_csv = tmp_path / "mixed.csv"
        monkeypatch.setattr(process_smiles_mod, "process_batch", _spy_process_batch)
        cnt = process_smiles_mod.process_smiles(
            str(smi_file), str(out_csv), batch_size=1, progress_interval=1
        )
        assert cnt == 2
        assert seen_batches and all(
            len(b) == 1 and b[0] is not None for b in seen_batches
        )
    else:
        monkeypatch.setattr(
            process_smiles_mod, "SmilesMolSupplier", lambda *_a, **_kw: _MixedSupplier()
        )
        monkeypatch.setattr(process_smiles_mod, "process_batch", _spy_process_batch)
        smi_file = tmp_path / "mixed.smi"
        smi_file.write_text("smiles\nINVALID\nCCO\n", encoding="utf-8")
        out_csv = tmp_path / "mixed.csv"
        process_smiles_mod.process_smiles(
            str(smi_file), str(out_csv), batch_size=1, progress_interval=1
        )
        assert seen_batches and all(None not in b for b in seen_batches)
