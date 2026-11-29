from pathlib import Path

import pytest
from plumbum import LocalPath, local


@pytest.fixture
def tmp(tmp_path: Path) -> LocalPath:
    return local.path(str(tmp_path))
