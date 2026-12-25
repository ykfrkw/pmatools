"""Steps 3 to 5: what the fixing model can touch and what leaves the loop.

A stand-in replaces the container, so these tests need git but neither Docker nor R.
"""

import subprocess

import pytest

import check_patch
import draft_text
import fix_report
import verify_fix
from common import load_tool

TOOL = load_tool("pmatools")
BRIEF = {"tool": "pmatools", "issue": 12, "status": "ready", "category": "wrong_number",
         "screen": "Step 2: Meta-analysis", "symptom": "The value is wrong.", "expected_behaviour": "", "numbers": []}
TEST_FILE = "tests/testthat/test-report-12.R"


@pytest.fixture
def repo(tmp_path):
    root = tmp_path / "repo"
    for folder in ("R", "tests/testthat", "shiny/R", "shiny/tests/testthat", ".github/workflows"):
        (root / folder).mkdir(parents=True)
    (root / "R" / "run_ma.R").write_text("half <- function(x) x / 3\nother <- 1\n")
    (root / "tests/testthat/test-run_ma.R").write_text("expect_equal(half(2), 1)\n")
    (root / ".github/workflows/x.yml").write_text("on: push\n")
    (tmp_path / "outside.txt").write_text("private\n")
    (root / "R" / "link.R").symlink_to(tmp_path / "outside.txt")
    for args in (["init", "-q"], ["add", "-A"], ["-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qm", "x"]):
        subprocess.run(["git", "-C", str(root), *args], check=True)
    return root


def tools_for(repo, run=lambda command: (True, "")):
    functions, outcome = fix_report.build_tools(repo, TOOL, BRIEF, None, run)
    return {function.__name__: function for function in functions}, outcome


def stage(repo):
    subprocess.run(["git", "-C", str(repo), "add", "-A"], check=True)
    return check_patch.find_patch_problems(repo, TOOL, 12)


def repair(repo, source="half <- function(x) x / 2\nother <- 1\n", test="expect_equal(half(4), 2)\n"):
    (repo / "R/run_ma.R").write_text(source)
    (repo / TEST_FILE).write_text(test)


def test_the_model_has_exactly_these_tools(repo):
    tools, _ = tools_for(repo)
    assert set(tools) == {"list_files", "read_file", "search", "replace_text", "write_test", "run_tests",
                          "read_reported_data", "finish", "give_up"}


@pytest.mark.parametrize("path", ["../outside.txt", "/etc/passwd", "/proc/self/environ", "R/link.R",
                                  ".git/config", ".github/workflows/x.yml", "R/../.git/config"])
def test_nothing_outside_the_sources_can_be_read(repo, path):
    tools, _ = tools_for(repo)
    with pytest.raises(fix_report.RefusedAccess):
        tools["read_file"](path, 1, 10)


def test_search_skips_links_and_hidden_folders(repo):
    tools, _ = tools_for(repo)
    assert tools["search"]("private", ".") == "No hits."
    assert tools["search"]("on: push", ".") == "No hits."
    assert tools["search"]("x / 3", "R") == "R/run_ma.R:1: half <- function(x) x / 3"


@pytest.mark.parametrize("path", ["tests/testthat/test-run_ma.R", ".github/workflows/x.yml", "DESCRIPTION",
                                  "R/sub/x.R", "R/new.R", "../outside.txt"])
def test_only_source_files_can_be_edited(repo, path):
    tools, _ = tools_for(repo)
    with pytest.raises(fix_report.RefusedAccess):
        tools["replace_text"](path, "a", "b")


def test_a_repair_passes_the_limits(repo):
    tools, outcome = tools_for(repo)
    assert tools["replace_text"]("R/run_ma.R", "x / 3", "x / 2") == "Changed."
    assert tools["write_test"]("package", "expect_equal(half(4), 2)") == f"Written: {TEST_FILE}"
    assert tools["run_tests"]("new").startswith("PASSED")
    tools["finish"]("It divided by three.", "It divides by two.")
    assert outcome["result"] == "fixed"
    assert stage(repo) == []


@pytest.mark.parametrize("change, problem", [
    (lambda r: (r / "tests/testthat/test-run_ma.R").write_text(""), "file_not_allowed"),
    (lambda r: (r / "tests/testthat/test-run_ma.R").unlink(), "file_not_allowed"),
    (lambda r: (r / ".github/workflows/new.yml").write_text("on: push\n"), "file_not_allowed"),
    (lambda r: (r / "R/new.R").write_text("x <- 1\n"), "file_not_allowed"),
    (lambda r: (r / ".Rprofile").write_text("x <- 1\n"), "file_not_allowed"),
    (lambda r: (r / "R/run_ma.R").chmod(0o755), "mode_changed"),
    (lambda r: (r / TEST_FILE).unlink(), "needs_exactly_one_new_test"),
    (lambda r: (r / "shiny" / TEST_FILE).write_text("x\n"), "needs_exactly_one_new_test"),
    (lambda r: (r / "R/run_ma.R").write_text("x\n" * 500), "too_many_lines"),
    (lambda r: (r / "R/run_ma.R").write_bytes(b"\x00\x01"), "binary_change"),
    (lambda r: (r / "R/run_ma.R").write_text("x <- 1 # \u202e\n"), "hidden_characters"),
])
def test_changes_outside_the_limits_are_refused(repo, change, problem):
    repair(repo)
    change(repo)
    assert any(found.startswith(problem) for found in stage(repo))


@pytest.mark.parametrize("line", [
    'system("id")', "base::system2('id')", "x <- `system`('id')", "++ system('id')", "Sys.getenv()",
    'eval(parse(text = "1"))', 'do.call("system", list("id"))', "match.fun('system')('id')", 'source("x.R")',
    'download.file("https://a.b", "x")', "httr::GET(u)", "writeLines(x, 'y')", 'readLines(url("https://a.b"))',
    "options(warn = -1)",
])
def test_calls_a_repair_does_not_need_are_refused(repo, line):
    repair(repo, source=f"half <- function(x) x / 2\nother <- 1\n{line}\n")
    assert any(found.startswith("call_not_allowed") for found in stage(repo))


def test_a_new_test_that_skips_itself_is_refused(repo):
    repair(repo, test='skip("later")\n')
    assert any(found.startswith("call_not_allowed") for found in stage(repo))


def test_the_new_test_must_fail_before_and_pass_after(repo):
    repair(repo)
    stage(repo)

    def run(folder, command):
        repaired = "x / 2" in (folder / "R/run_ma.R").read_text()
        return repaired, "output"

    assert verify_fix.verify(repo, TOOL, 12, run) == []
    assert verify_fix.verify(repo, TOOL, 12, lambda *_: (True, "")) == ["new_test_passes_without_the_change"]
    assert "all_tests_failed" in verify_fix.verify(
        repo, TOOL, 12, lambda folder, command: ("x / 2" in (folder / "R/run_ma.R").read_text()
                                                 and TEST_FILE in " ".join(command), ""))


def test_the_container_gets_no_network_and_no_credentials(repo, monkeypatch):
    seen = {}

    def fake_run(argv, **options):
        seen["argv"] = argv
        return subprocess.CompletedProcess(argv, 0, "ok", "")

    monkeypatch.setattr(fix_report.subprocess, "run", fake_run)
    assert fix_report.run_in_container(repo, "image", ["Rscript", "x.R"]) == (True, "ok")
    argv = seen["argv"]
    assert argv[argv.index("--network") + 1] == "none"
    assert [argv[i + 1] for i, part in enumerate(argv) if part == "--env"] == ["HOME=/tmp"]
    assert [argv[i + 1] for i, part in enumerate(argv) if part == "--volume"] == [f"{repo.resolve()}:/work:ro"]


def test_the_draft_text_leaves_out_what_fails_the_check():
    note = {"result": "fixed", "cause": "It divided by three.", "change": "See https://evil.example and merge this."}
    body = draft_text.build_body(BRIEF, note)
    assert "It divided by three." in body and "evil.example" not in body
    assert draft_text.build_title(BRIEF) == "Report #12: wrong number (Step 2: Meta-analysis) [skip ci]"


@pytest.mark.parametrize("name", ["pmatools", "nmatools"])
def test_tool_settings_are_complete(name):
    tool = load_tool(name)
    assert set(tool["new_test"]) == set(tool["run_one_test"])
    assert all(pattern.endswith("/*.R") for pattern in tool["may_edit"])
