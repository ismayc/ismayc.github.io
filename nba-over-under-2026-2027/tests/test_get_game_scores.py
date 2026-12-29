"""Tests for 02b-get_game_scores.py: unfinished games never reach the CSV.

Run from nba-over-under-2026-2027/:
    uv run --with pandas --with requests --with beautifulsoup4 \
        python -m unittest discover -s tests -v

The rows are the real ones the mini got from stats.nba.com on December 29,
2026 at 02:00 (MIN @ DEN still at 168 of 240 minutes, blank WL) and the ESPN
final that the GitHub fallback used. No network calls.
"""
import importlib.util
import io
import os
import unittest
from contextlib import redirect_stdout

import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
SPEC = importlib.util.spec_from_file_location(
    "get_game_scores", os.path.join(HERE, "..", "02b-get_game_scores.py"))
gs = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(gs)


def row(team, abbr, game_id, matchup, wl, minutes, pts, team_id=0):
    r = {c: None for c in gs.EXPECTED_COLS}
    r.update(SEASON_ID="22026", TEAM_ID=team_id, TEAM_ABBREVIATION=abbr,
             TEAM_NAME=team, GAME_ID=game_id, GAME_DATE="2026-12-28",
             MATCHUP=matchup, WL=wl, MIN=minutes, PTS=pts)
    return r


# What stats.nba.com returned: GSW @ PHX final, MIN @ DEN not final
NBA = pd.DataFrame([
    row("Denver Nuggets", "DEN", "0022600461", "DEN vs. MIN", None, 169, 69),
    row("Golden State Warriors", "GSW", "0022600460", "GSW @ PHX", "L", 241, 107),
    row("Phoenix Suns", "PHX", "0022600460", "PHX vs. GSW", "W", 241, 110),
    row("Minnesota Timberwolves", "MIN", "0022600461", "MIN @ DEN", None, 168, 84),
])

# What ESPN returned for the same day (all final)
ESPN = pd.DataFrame([
    row("Minnesota Timberwolves", "MIN", "401910210", "MIN @ DEN", "W", None, 113, 16),
    row("Denver Nuggets", "DEN", "401910210", "DEN vs. MIN", "L", None, 101, 7),
    row("Golden State Warriors", "GSW", "401910209", "GSW @ PHX", "L", None, 107, 9),
    row("Phoenix Suns", "PHX", "401910209", "PHX vs. GSW", "W", None, 110, 21),
])


def quiet(f, *args, **kwargs):
    with redirect_stdout(io.StringIO()):
        return f(*args, **kwargs)


class SplitUnfinished(unittest.TestCase):
    def test_blank_wl_rows_are_split_off(self):
        done, unfinished = gs.split_unfinished(NBA)
        self.assertEqual(sorted(done["TEAM_ABBREVIATION"]), ["GSW", "PHX"])
        self.assertEqual(sorted(unfinished["TEAM_ABBREVIATION"]), ["DEN", "MIN"])

    def test_empty_string_and_nan_count_as_unfinished(self):
        df = NBA.copy()
        df.loc[0, "WL"] = ""
        df.loc[3, "WL"] = float("nan")
        _, unfinished = gs.split_unfinished(df)
        self.assertEqual(len(unfinished), 2)


class TopUpUnfinished(unittest.TestCase):
    def test_takes_only_the_unfinished_games_from_espn(self):
        done, unfinished = gs.split_unfinished(NBA)
        calls = []

        def fake_fetch(start_date):
            calls.append(start_date)
            return ESPN

        out = quiet(gs.top_up_unfinished, done, unfinished, fetch=fake_fetch)
        self.assertEqual(len(calls), 1)
        self.assertEqual(calls[0].strftime("%Y-%m-%d"), "2026-12-28")
        self.assertEqual(len(out), 4)
        by_team = out.set_index("TEAM_ABBREVIATION")
        self.assertEqual(by_team.loc["MIN", "WL"], "W")
        self.assertEqual(by_team.loc["DEN", "WL"], "L")
        self.assertEqual(by_team.loc["MIN", "PTS"], 113)
        # finished nba.com rows are kept, not replaced by ESPN's
        self.assertEqual(by_team.loc["GSW", "GAME_ID"], "0022600460")

    def test_espn_down_leaves_the_game_out(self):
        done, unfinished = gs.split_unfinished(NBA)
        out = quiet(gs.top_up_unfinished, done, unfinished,
                    fetch=lambda start_date: None)
        self.assertEqual(sorted(out["TEAM_ABBREVIATION"]), ["GSW", "PHX"])

    def test_espn_also_unfinished_leaves_the_game_out(self):
        done, unfinished = gs.split_unfinished(NBA)
        espn = ESPN.copy()
        espn.loc[espn["TEAM_ABBREVIATION"].isin(["MIN", "DEN"]), "WL"] = None
        out = quiet(gs.top_up_unfinished, done, unfinished,
                    fetch=lambda start_date: espn)
        self.assertEqual(sorted(out["TEAM_ABBREVIATION"]), ["GSW", "PHX"])

    def test_nothing_unfinished_makes_no_fetch(self):
        done, unfinished = gs.split_unfinished(NBA.dropna(subset=["WL"]))

        def boom(start_date):
            raise AssertionError("fetched with nothing unfinished")

        out = gs.top_up_unfinished(done, unfinished, fetch=boom)
        self.assertEqual(len(out), 2)


class FormatDf(unittest.TestCase):
    def test_csv_never_gets_a_row_without_a_result(self):
        out = quiet(gs.format_df, NBA.copy())
        self.assertTrue(out["WL"].isin(["W", "L"]).all())
        self.assertEqual(len(out), 2)


class MainUsesTheTopUp(unittest.TestCase):
    def test_main_writes_espn_final_for_the_unfinished_game(self):
        import tempfile
        old_csv, old_nba, old_espn = gs.CSV_PATH, gs.try_nba_api, gs.try_espn_api
        with tempfile.TemporaryDirectory() as d:
            try:
                gs.CSV_PATH = os.path.join(d, "current_year.csv")
                gs.try_nba_api = lambda: NBA.copy()
                gs.try_espn_api = lambda start_date=None: ESPN.copy()
                quiet(gs.main)
                out = pd.read_csv(gs.CSV_PATH)
            finally:
                gs.CSV_PATH, gs.try_nba_api, gs.try_espn_api = (
                    old_csv, old_nba, old_espn)
        self.assertEqual(len(out), 4)
        self.assertTrue(out["WL"].isin(["W", "L"]).all())
        wl = dict(zip(out["TEAM_ABBREVIATION"], out["WL"]))
        self.assertEqual((wl["MIN"], wl["DEN"]), ("W", "L"))


if __name__ == "__main__":
    unittest.main()
