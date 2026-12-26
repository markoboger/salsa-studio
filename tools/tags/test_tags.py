"""Tests for generate_tags.py / clip_tags.json.  Run:  .venv/bin/python -m pytest -q test_tags.py"""
import json
import os
import subprocess
import sys

import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import generate_tags as gt  # noqa: E402

SRC = os.path.join(HERE, "src")


@pytest.fixture(scope="module")
def data():
    return gt.build(SRC)


@pytest.fixture(scope="module")
def clips(data):
    return data["clips"]


def facet_of(tag):
    return gt.TAXONOMY[tag][0]


def by_source(clips, batch):
    return [c for c in clips.values() if c["batch"] == batch]


# ---------------------------------------------------------------- coverage

def test_every_catalog_clip_is_tagged(clips):
    index = json.load(open(os.path.join(SRC, "index.json"), encoding="utf-8"))["clips"]
    assert len(index) == 237
    missing = [cid for cid in index if cid not in clips]
    assert missing == []
    assert sum(1 for c in clips.values() if c["kind"] == "youtube") == len(index)


def test_built_in_figures_are_tagged(clips):
    for tid, _ in gt.BUILT_IN_TAKES + gt.BUILT_IN_DSL:
        assert tid in clips, tid


def test_output_file_matches_generator(data, tmp_path):
    out = tmp_path / "clip_tags.json"
    subprocess.run([sys.executable, os.path.join(HERE, "generate_tags.py"), "--out", str(out)], check=True)
    assert json.load(open(out, encoding="utf-8")) == json.loads(json.dumps(data, ensure_ascii=False))


def test_deterministic(data):
    assert gt.build(SRC) == data


# ---------------------------------------------------------------- tag hygiene

def test_every_tag_is_defined_in_taxonomy(clips):
    for c in clips.values():
        for t in c["tags"]:
            assert t in gt.TAXONOMY, (c["id"], t)
        assert c["tagIds"] == [gt.tag_id(t) for t in c["tags"]]


def test_tag_ids_unique():
    ids = [gt.tag_id(t) for t in gt.TAXONOMY]
    assert len(ids) == len(set(ids))


def test_tags_unique_and_facet_ordered(clips):
    for c in clips.values():
        assert len(c["tags"]) == len(set(c["tags"])), c["id"]
        assert c["tags"] == gt.order_tags(set(c["tags"])), c["id"]
        flat = [t for f in gt.FACET_ORDER for t in c["facets"].get(f, [])]
        assert sorted(flat) == sorted(c["tags"])


def test_every_clip_has_style_level_and_content(clips):
    for c in clips.values():
        assert len(c["tags"]) >= 3, (c["id"], c["tags"])
        styles = [t for t in c["tags"] if facet_of(t) == gt.STYLE and t in ("Cuban", "Linear")]
        levels = [t for t in c["tags"] if facet_of(t) == gt.LEVEL]
        content = [t for t in c["tags"] if facet_of(t) in (gt.FIGURE, gt.ELEMENT, gt.POSITION)]
        assert len(styles) == 1, (c["id"], c["tags"])
        assert len(levels) == 1, (c["id"], c["tags"])
        assert content, (c["id"], c["tags"])


def test_no_unused_or_orphan_or_catchall_tags(data, clips):
    n = len(clips)
    counts = {t["tag"]: t["count"] for f in data["taxonomy"].values() for t in f}
    assert set(counts) == set(gt.TAXONOMY)
    unused = [t for t, k in counts.items() if k == 0]
    assert unused == []
    orphans = [t for t, k in counts.items() if k == 1]
    assert len(orphans) <= 3, orphans  # only canonical single figures (Dile Que No, Exhibela, New York)
    # no content tag covers more than 65% of the clips (Style/Level facets are allowed to be broader)
    big = [t for t, k in counts.items() if gt.TAXONOMY[t][0] in (gt.FIGURE, gt.ELEMENT, gt.POSITION) and k > 0.65 * n]
    assert big == [], big


def test_taxonomy_counts_match_clips(data, clips):
    for f in data["taxonomy"].values():
        for t in f:
            assert t["count"] == sum(1 for c in clips.values() if t["tag"] in c["tags"])


def test_aliases_point_to_taxonomy_tags(data):
    for a, t in data["aliases"].items():
        assert t in gt.TAXONOMY, a


# ---------------------------------------------------------------- style / level per source

def test_styles_per_source(clips):
    assert all("Linear" in c["tags"] and "On1" in c["tags"] for c in by_source(clips, "dance_dojo_on1"))
    assert all("Linear" in c["tags"] and "On1" not in c["tags"] and "Cuban" not in c["tags"]
               for c in by_source(clips, "library_of_dance_more") + by_source(clips, "library_of_dance"))
    assert all("Cuban" in c["tags"] and "Linear" not in c["tags"] for c in by_source(clips, "training_84"))
    assert len(by_source(clips, "dance_dojo_on1")) == 75
    assert len(by_source(clips, "library_of_dance_more")) == 78
    assert len(by_source(clips, "training_84")) == 84


def test_dance_dojo_levels_follow_playlist_category(clips):
    meta = {m["id"]: m for m in json.load(open(os.path.join(SRC, "extra_meta.json"), encoding="utf-8"))}
    want = {"Beginner": "Basic", "Intermediate": "Intermediate", "Advanced": "Advanced"}
    for c in by_source(clips, "dance_dojo_on1"):
        lvl = meta[c["id"]]["category"].split()[0]
        assert want[lvl] in c["tags"], (c["id"], c["tags"])


# ---------------------------------------------------------------- spot checks, all sources

SPOT = {
    # Dance Dojo
    "yt:dance_dojo_on1:01": {"Linear", "On1", "Basic", "Basic Step"},
    "yt:dance_dojo_on1:04": {"Linear", "On1", "Basic", "Cross Body Lead"},
    "yt:dance_dojo_on1:14": {"Left Turn", "Turn", "Basic"},
    "yt:dance_dojo_on1:26": {"Hammerlock", "Turn"},
    "yt:dance_dojo_on1:45": {"Copa", "Intermediate"},
    "yt:dance_dojo_on1:56": {"Mariposa", "Intermediate"},
    "yt:dance_dojo_on1:70": {"Turn", "Intermediate"},
    "yt:dance_dojo_on1:76": {"Hand Change", "Advanced"},
    # Library of Dance
    "yt:library_of_dance_more:cbr": {"Linear", "Basic", "Cross Body Lead"},
    "yt:library_of_dance_more:lba": {"Basic", "Basic Step"},
    "yt:library_of_dance_more:som": {"Sombrero", "Turn"},
    "yt:library_of_dance_more:tin": {"Left Turn", "Double / Triple Turn", "Advanced"},
    "yt:library_of_dance_more:atd": {"Arch Turn"},
    "yt:library_of_dance_more:dcr": {"Copa"},
    "yt:library_of_dance_more:btb": {"Hand Change"},
    "yt:library_of_dance_more:occ": {"Ochos"},
    # Yant y Polina (Cuban)
    "yt:K9jNJCZ420E:01": {"Cuban", "Basic", "Basic Step", "Closed Position"},
    "yt:K9jNJCZ420E:02": {"Cuban", "Basic Step", "Open Position"},
    "yt:K9jNJCZ420E:07": {"Dile Que No", "Cuban"},
    "yt:K9jNJCZ420E:08": {"Guapea"},
    "yt:K9jNJCZ420E:12": {"Enchufla", "Basic"},
    "yt:K9jNJCZ420E:14": {"Enchufla", "Advanced"},
    "yt:K9jNJCZ420E:24": {"Sombrero"},
    "yt:K9jNJCZ420E:26": {"Sombrero"},  # Corona
    # jose lunares (Cuban)
    "yt:ekuRErhF_l4:02": {"Setenta", "Advanced"},
    "yt:ekuRErhF_l4:15": {"Enchufla", "Paseala", "Combination"},
    "yt:ekuRErhF_l4:27": {"Crossed Hands"},
    "yt:ekuRErhF_l4:33": {"Crossed Hands", "Advanced"},
    "yt:ekuRErhF_l4:45": {"Siete", "Cuban"},
    "yt:ekuRErhF_l4:50": {"Enchufla", "Coca-Cola", "Combination"},
    "yt:ekuRErhF_l4:12": {"Candado", "Cuddle Position"},
    # built-ins
    "take:basic": {"Linear", "Basic", "Basic Step", "Closed Position"},
    "take:crossbody-lead": {"Cross Body Lead", "Basic"},
    "dsl:guapea": {"Cuban", "Guapea", "Basic"},
}


@pytest.mark.parametrize("cid,expected", sorted(SPOT.items()))
def test_spot_checks(clips, cid, expected):
    assert expected <= set(clips[cid]["tags"]), (cid, clips[cid]["tags"])


NEGATIVE = {
    "yt:dance_dojo_on1:70": {"Setenta"},        # clip number 70 in the file stem must not become Setenta
    "yt:dance_dojo_on1:02": {"Combination"},    # two basic-step variants are not a combination
    "yt:library_of_dance_more:hgs": {"Combination"},
    "yt:ekuRErhF_l4:31": {"Combination"},       # OchentaYCuatro = 84
    "yt:K9jNJCZ420E:03": {"Combination"},       # closed-open transition
    "take:she-goes": {"Advanced", "Combination"},
}


@pytest.mark.parametrize("cid,forbidden", sorted(NEGATIVE.items()))
def test_negative_spot_checks(clips, cid, forbidden):
    assert not (forbidden & set(clips[cid]["tags"])), (cid, clips[cid]["tags"])


def test_cross_author_families_join_sources(clips):
    """The point of the tags: the same figure from different authors shares a tag."""
    for tag, authors in {
        "Sombrero": {"Yant y Polina (Poly Na)", "jose lunares 2", "Library of Dance"},
        "Setenta": {"Yant y Polina (Poly Na)", "jose lunares 2"},
        "Cross Body Lead": {"Dance Dojo", "Library of Dance"},
        "Shoulder Catch": {"Dance Dojo", "Library of Dance"},
        "Ochos": {"Dance Dojo", "Library of Dance"},
        "Basic Step": {"Dance Dojo", "Library of Dance", "Yant y Polina (Poly Na)", "Salsa Studio"},
    }.items():
        got = {c["author"] for c in clips.values() if tag in c["tags"]}
        assert authors <= got, (tag, got)


def test_manual_overrides_reference_known_clips_and_tags(clips):
    for cid, tags in gt.MANUAL.items():
        assert cid in clips, cid
        for t in tags:
            assert t in gt.TAXONOMY, t
