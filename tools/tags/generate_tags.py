#!/usr/bin/env python3
"""Deterministic multi-tag generator for the Salsa Studio clip catalog.

Reads local copies of
  - training_prompthmr/index.json   (which clips Salsa Studio can play; defines the clip set)
  - youtube_training_clips.json     (Yant y Polina / jose lunares labels, on-screen labels, categories)
  - extra_meta.json                 (Dance Dojo / Library of Dance labels + playlist level, extracted
                                     read-only from ExtraTrainingClips.scala)
and writes clip_tags.json: several tags per clip, grouped into facets (Style, Level, Figure, Element, Position).

Usage:
  python3 generate_tags.py [--src DIR] [--out clip_tags.json]
"""
from __future__ import annotations

import argparse
import json
import os
import re
import unicodedata
from collections import Counter, OrderedDict

HERE = os.path.dirname(os.path.abspath(__file__))

# ----------------------------------------------------------------------------------------------
# Taxonomy
# ----------------------------------------------------------------------------------------------

STYLE, LEVEL, FIGURE, ELEMENT, POSITION = "Style", "Level", "Figure", "Element", "Position"
FACET_ORDER = [STYLE, LEVEL, FIGURE, ELEMENT, POSITION]

# tag -> (facet, description). Tag names are the English UI labels; ids are derived (slug) for storage.
TAXONOMY: "OrderedDict[str, tuple[str, str]]" = OrderedDict([
    # Style (dance style / timing as taught by the source)
    ("Cuban", (STYLE, "Cuban salsa / Casino, circular figures (Rueda de Casino vocabulary)")),
    ("Linear", (STYLE, "Linear salsa (slot), Cross-Body based")),
    ("On1", (STYLE, "Taught and counted On1 (explicit in the source titles)")),
    # Level
    ("Basic", (LEVEL, "Beginner level (Dance Dojo 'Beginner', basic steps, first figures)")),
    ("Intermediate", (LEVEL, "Intermediate level")),
    ("Advanced", (LEVEL, "Advanced level (Dance Dojo 'Advanced', 'complicado' / 'con sabor' figures, long combinations)")),
    # Figure families: named figures that recur across authors under different names
    ("Basic Step", (FIGURE, "Basic step in any variant (Side, Back, Cumbia, closed/open Cuban basic)")),
    ("Cross Body Lead", (FIGURE, "Cross Body Lead and variants (Reverse, Repeated, Cross-Body Transition)")),
    ("Right Turn", (FIGURE, "Follower's or leader's right / outside turn")),
    ("Left Turn", (FIGURE, "Left / inside turn")),
    ("Spot Turn", (FIGURE, "Spot turn (incl. back spot turn, chained spot turns)")),
    ("Double / Triple Turn", (FIGURE, "Double or triple turns, 360")),
    ("Free Spin", (FIGURE, "Free spin of the follower")),
    ("Dile Que No", (FIGURE, "Dile Que No (Cuban Cross Body Lead equivalent)")),
    ("Guapea", (FIGURE, "Guapea")),
    ("Enchufla", (FIGURE, "Enchufla and combinations starting with Enchufla")),
    ("Vacilala", (FIGURE, "Vacilala / Vacila / Vacilan los dos")),
    ("Exhibela", (FIGURE, "Exhibela")),
    ("Paseala", (FIGURE, "Paseala / Pasea figures (walk-around)")),
    ("Prima", (FIGURE, "Prima and Prima con la hermana / familia")),
    ("Setenta", (FIGURE, "Setenta (70) family")),
    ("Sombrero", (FIGURE, "Sombrero family (incl. Corona, Juana la Cubana, Sombrero Neck Roll)")),
    ("Coca-Cola", (FIGURE, "Coca-Cola turn and figures containing it")),
    ("Dedo", (FIGURE, "Dedo / El Uno, El Dos ... finger-count figures")),
    ("Siete", (FIGURE, "Siete family")),
    ("Bayamo", (FIGURE, "Bayamo")),
    ("Candado", (FIGURE, "Candado (lock / embrace)")),
    ("Copa", (FIGURE, "Copa family (Cradle Copa, Rainbow Copa, Free Copa)")),
    ("Ochos", (FIGURE, "Ochos (Cuban eights, leader or follower solo)")),
    ("Shoulder Catch", (FIGURE, "Shoulder catch")),
    ("Change of Place", (FIGURE, "Change of Place / Position Change")),
    ("Suave", (FIGURE, "Suave (The Suave, Senor Suave, El Suave)")),
    ("Arch Turn", (FIGURE, "Arch turn")),
    ("Cradle", (FIGURE, "Cradle position / cradle figures")),
    ("Dishrag", (FIGURE, "Dishrag")),
    ("Matador", (FIGURE, "Matador")),
    ("Sweetheart", (FIGURE, "Sweetheart")),
    ("Windows", (FIGURE, "Windows")),
    ("Mixmaster", (FIGURE, "Mixmaster")),
    ("He Goes She Goes", (FIGURE, "He Goes, She Goes")),
    ("Hammerlock", (FIGURE, "Hammerlock")),
    ("Wrap", (FIGURE, "Wrap / pretzel / barrel wrap")),
    ("Mariposa", (FIGURE, "Mariposa / butterfly")),
    ("Crossed Hands", (FIGURE, "Figures danced from a crossed two-hand hold (Cuban 'con dos manos cruzadas')")),
    ("Dip", (FIGURE, "Dip")),
    ("New York", (FIGURE, "New York walk / side break")),
    ("Hesitation", (FIGURE, "Hesitation / checks")),
    # Element: cross-cutting movement properties
    ("Turn", (ELEMENT, "Contains any turn or spin")),
    ("Hand Change", (ELEMENT, "Hand change / behind-the-back hand change / hand switch")),
    ("Walk / Traveling", (ELEMENT, "Traveling figures, walks, paseos")),
    ("Break", (ELEMENT, "Breaks (back break, crossover break, fallaway break)")),
    ("Armwork / Styling", (ELEMENT, "Arm work, hand styling, shines for the arms")),
    ("Combination", (ELEMENT, "Combination of several figures in one clip")),
    # Position
    ("Closed Position", (POSITION, "Starts / danced in closed position")),
    ("Open Position", (POSITION, "Starts / danced in open position")),
    ("Cuddle Position", (POSITION, "Cuddle / embracing position")),
])

def _strip(s: str) -> str:
    return "".join(c for c in unicodedata.normalize("NFKD", s) if not unicodedata.combining(c))


def tag_id(name: str) -> str:
    return re.sub(r"[^a-z0-9]+", "-", _strip(name).lower()).strip("-")


# Search aliases (Spanish / spelling variants) -> tag. Used by the UI search, not stored per clip.
ALIASES = {
    "casino": "Cuban", "rueda": "Cuban", "cubana": "Cuban", "on 1": "On1", "on-1": "On1", "la style": "Linear",
    "ny style": "Linear", "beginner": "Basic", "basico": "Basic",
    "cross body": "Cross Body Lead", "crossbody": "Cross Body Lead", "cross-body": "Cross Body Lead",
    "dile que no": "Dile Que No", "enchufla": "Enchufla", "70": "Setenta", "setenta": "Setenta",
    "corona": "Sombrero", "sombrero": "Sombrero", "coca cola": "Coca-Cola", "coca-cola": "Coca-Cola",
    "el uno": "Dedo", "el dos": "Dedo", "vacila": "Vacilala", "pasea": "Paseala", "paseala": "Paseala",
    "inside turn": "Left Turn", "outside turn": "Right Turn", "vuelta": "Turn", "giro": "Turn",
    "pretzel": "Wrap", "candado": "Candado", "mariposa": "Mariposa", "butterfly": "Mariposa",
    "combo": "Combination", "combination": "Combination", "cerrado": "Closed Position",
    "abierto": "Open Position", "abrazando": "Cuddle Position", "cuddle": "Cuddle Position",
    "ocho": "Ochos", "copa": "Copa", "dip": "Dip",
}

# ----------------------------------------------------------------------------------------------
# Catalog loading
# ----------------------------------------------------------------------------------------------

AUTHOR_NAMES = {"DanceDojo": "Dance Dojo", "LibraryOfDance": "Library of Dance"}

BUILT_IN_TAKES = [  # CaptureTake (Library of Dance), menu values are the labels
    ("take:basic", "BasicStep"),
    ("take:crossbody-lead", "Crossbody Lead"),
    ("take:spot-turn", "Spot Turn"),
    ("take:she-goes", "She Goes, He Goes, She Goes"),
    ("take:behind-the-back-spot-turn", "Behind-the-Back Hand Change, Spot Turn"),
    ("take:inside-turn", "Inside Turn"),
]

BUILT_IN_DSL = [  # procedural Figures.all
    ("dsl:basicStep", "Basic Step"),
    ("dsl:koordination", "Koordination"),
    ("dsl:cucaracha", "Cucaracha"),
    ("dsl:guapea", "Guapea"),
]


def load_catalog(src: str) -> list[dict]:
    idx = json.load(open(os.path.join(src, "index.json"), encoding="utf-8"))["clips"]
    yt = {c["id"]: c for c in json.load(open(os.path.join(src, "youtube_training_clips.json"), encoding="utf-8"))["clips"]}
    ex = {m["id"]: m for m in json.load(open(os.path.join(src, "extra_meta.json"), encoding="utf-8"))}
    clips = []
    for cid, entry in idx.items():
        if cid in ex:
            m = ex[cid]
            clips.append(dict(id=cid, kind="youtube", batch=entry["batch"], author=AUTHOR_NAMES.get(m["author"], m["author"]),
                              label=m["label"], category=m.get("category"), slug=m["stem"]))
        elif cid in yt:
            y = yt[cid]
            clips.append(dict(id=cid, kind="youtube", batch=entry["batch"], author=y["author"],
                              label=y["onScreenLabel"], category=y.get("category"), slug=y["slug"]))
        else:
            raise KeyError(f"clip {cid} in index.json has no metadata in youtube_training_clips.json / extra_meta.json")
    for tid, label in BUILT_IN_TAKES:
        clips.append(dict(id=tid, kind="built-in-take", batch="library_of_dance", author="Library of Dance",
                          label=label, category=None, slug=label))
    for fid, label in BUILT_IN_DSL:
        clips.append(dict(id=fid, kind="built-in-dsl", batch="salsa_studio", author="Salsa Studio",
                          label=label, category=None, slug=label))
    return clips


# ----------------------------------------------------------------------------------------------
# Rules
# ----------------------------------------------------------------------------------------------

def norm(s: str | None) -> str:
    s = _strip(s or "").lower()
    s = s.replace("_", " ").replace("-", " ")
    return re.sub(r"\s+", " ", s).strip()


def has(text: str, *patterns: str) -> bool:
    return any(re.search(p, text) for p in patterns)


# Library of Dance clips whose manifest label is only an exit name; resolved from the LoD figure code.
LOD_LABEL_FIX = {
    "atd": "Arch Turn with Deney Terrio Exit",
    "ath": "Arch Turn with High Low Exit",
    "dcr": "Double Rainbow Copa with Reverse Exit",
}

# Explicit per-clip element tags where the figure name alone does not reveal the movement
# (figure content known from the dance vocabulary). Keys are clip ids.
MANUAL: dict[str, list[str]] = {
    "yt:dance_dojo_on1:15": ["Left Turn"],
    "yt:dance_dojo_on1:20": ["Break"],
    # Dance Dojo
    "yt:dance_dojo_on1:05": ["Change of Place"],
    "yt:dance_dojo_on1:06": ["Break"],
    "yt:dance_dojo_on1:07": ["Hesitation"],
    "yt:dance_dojo_on1:12": ["Hand Change"],
    "yt:dance_dojo_on1:18": ["Suave"],
    "yt:dance_dojo_on1:19": ["Hand Change"],
    "yt:dance_dojo_on1:23": ["Change of Place"],
    "yt:dance_dojo_on1:25": ["Walk / Traveling"],
    "yt:dance_dojo_on1:26": ["Hammerlock", "Turn"],
    "yt:dance_dojo_on1:27": ["Turn", "Hand Change"],
    "yt:dance_dojo_on1:28": ["Wrap"],
    "yt:dance_dojo_on1:29": ["Hand Change"],
    "yt:dance_dojo_on1:30": ["Turn", "Walk / Traveling"],
    "yt:dance_dojo_on1:31": ["Hand Change"],
    "yt:dance_dojo_on1:32": ["Wrap", "Turn"],
    "yt:dance_dojo_on1:33": ["Hammerlock", "Hand Change", "Combination"],
    "yt:dance_dojo_on1:35": ["Armwork / Styling", "Turn"],
    "yt:dance_dojo_on1:36": ["Hand Change"],
    "yt:dance_dojo_on1:40": ["Walk / Traveling"],
    "yt:dance_dojo_on1:45": ["Copa"],
    "yt:dance_dojo_on1:46": ["Wrap"],
    "yt:dance_dojo_on1:47": ["Wrap", "Turn"],
    "yt:dance_dojo_on1:51": ["Armwork / Styling"],
    "yt:dance_dojo_on1:54": ["Hand Change"],
    "yt:dance_dojo_on1:55": ["Turn"],
    "yt:dance_dojo_on1:56": ["Mariposa", "Turn"],
    "yt:dance_dojo_on1:59": ["Mariposa", "Turn"],
    "yt:dance_dojo_on1:60": ["Hand Change"],
    "yt:dance_dojo_on1:61": ["Walk / Traveling", "Turn"],
    "yt:dance_dojo_on1:62": ["Walk / Traveling", "Turn"],
    "yt:dance_dojo_on1:64": ["Cuddle Position", "Wrap"],
    "yt:dance_dojo_on1:65": ["Turn", "Hand Change"],
    "yt:dance_dojo_on1:66": ["Armwork / Styling", "Hand Change"],
    "yt:dance_dojo_on1:67": ["Suave"],
    "yt:dance_dojo_on1:68": ["Wrap"],
    "yt:dance_dojo_on1:69": ["Mariposa", "Combination"],
    "yt:dance_dojo_on1:70": ["Turn"],
    "yt:dance_dojo_on1:72": ["Armwork / Styling"],
    "yt:dance_dojo_on1:73": ["Turn", "Hand Change"],
    "yt:dance_dojo_on1:74": ["Armwork / Styling", "Hand Change"],
    "yt:dance_dojo_on1:75": ["Turn", "Wrap"],
    "yt:dance_dojo_on1:76": ["Hand Change"],
    "yt:dance_dojo_on1:77": ["Turn"],
    "yt:dance_dojo_on1:78": ["Turn", "Wrap"],
    "yt:dance_dojo_on1:79": ["Turn"],
    "yt:dance_dojo_on1:80": ["Turn", "Walk / Traveling"],
    "yt:dance_dojo_on1:81": ["Hand Change", "Turn"],
    "yt:dance_dojo_on1:82": ["Turn", "Wrap"],
    "yt:dance_dojo_on1:83": ["Turn", "Double / Triple Turn"],
    "yt:dance_dojo_on1:84": ["Turn", "Double / Triple Turn", "Combination"],
    "yt:dance_dojo_on1:85": ["Turn"],
    # Library of Dance (more)
    "yt:library_of_dance_more:brr": ["Turn"],
    "yt:library_of_dance_more:brc": ["Turn", "Combination"],
    "yt:library_of_dance_more:cbx": ["Turn", "Wrap"],
    "yt:library_of_dance_more:cwp": ["Turn"],
    "yt:library_of_dance_more:whp": ["Turn"],
    "yt:library_of_dance_more:yoy": ["Hand Change"],
    "yt:library_of_dance_more:lfl": ["Turn"],
    "yt:library_of_dance_more:hcr": ["Armwork / Styling"],
    "yt:library_of_dance_more:hmj": ["Armwork / Styling"],
    "yt:library_of_dance_more:hpj": ["Armwork / Styling"],
    "yt:library_of_dance_more:sch": ["Walk / Traveling"],
    "yt:library_of_dance_more:ghs": ["Hand Change"],
    "yt:library_of_dance_more:ofs": ["Armwork / Styling"],
    "yt:library_of_dance_more:atd": ["Arch Turn"],
    "yt:library_of_dance_more:ath": ["Arch Turn"],
    "yt:library_of_dance_more:dcr": ["Copa"],
    # Yant y Polina (K9)
    "yt:K9jNJCZ420E:05": ["Change of Place", "Hand Change"],
    "yt:K9jNJCZ420E:06": ["Change of Place", "Hand Change", "Turn"],
    "yt:K9jNJCZ420E:09": ["Exhibela"],
    "yt:K9jNJCZ420E:10": ["Vacilala"],
    "yt:K9jNJCZ420E:11": ["Paseala", "Walk / Traveling"],
    "yt:K9jNJCZ420E:18": ["Dedo"],
    "yt:K9jNJCZ420E:19": ["Dedo"],
    "yt:K9jNJCZ420E:26": ["Sombrero"],
    "yt:K9jNJCZ420E:27": ["Sombrero"],
    "yt:K9jNJCZ420E:28": ["Candado", "Wrap", "Cuddle Position"],
    "yt:K9jNJCZ420E:30": ["Bayamo"],
    # jose lunares (eku)
    "yt:ekuRErhF_l4:12": ["Candado", "Wrap", "Cuddle Position"],
    "yt:ekuRErhF_l4:13": ["Cuddle Position"],
    "yt:ekuRErhF_l4:14": ["Cuddle Position"],
    "yt:ekuRErhF_l4:26": ["Bayamo"],
    "yt:ekuRErhF_l4:49": ["Suave", "Siete"],
    # jose lunares: category "Con dos manos (cruzadas)" = crossed two-hand hold figures
    "yt:ekuRErhF_l4:27": ["Crossed Hands", "Turn"],
    "yt:ekuRErhF_l4:28": ["Crossed Hands"],
    "yt:ekuRErhF_l4:29": ["Crossed Hands"],
    "yt:ekuRErhF_l4:30": ["Crossed Hands"],
    "yt:ekuRErhF_l4:31": ["Crossed Hands"],
    "yt:ekuRErhF_l4:32": ["Crossed Hands"],
    "yt:ekuRErhF_l4:33": ["Crossed Hands"],
    "yt:ekuRErhF_l4:34": ["Crossed Hands"],
    "yt:ekuRErhF_l4:35": ["Crossed Hands"],
    "yt:ekuRErhF_l4:36": ["Crossed Hands", "Turn"],
    "yt:ekuRErhF_l4:37": ["Armwork / Styling"],
    "yt:ekuRErhF_l4:38": ["Armwork / Styling", "Crossed Hands"],
    "yt:ekuRErhF_l4:39": ["Armwork / Styling"],
    "yt:ekuRErhF_l4:40": ["Armwork / Styling"],
    "yt:ekuRErhF_l4:51": ["Turn"],
    "yt:ekuRErhF_l4:52": ["Turn"],
    "yt:ekuRErhF_l4:53": ["Turn"],
    "yt:ekuRErhF_l4:54": ["Turn"],
    "yt:ekuRErhF_l4:24": ["Wrap"],
    "yt:ekuRErhF_l4:13": ["Wrap"],
    "yt:ekuRErhF_l4:14": ["Wrap"],
    "yt:K9jNJCZ420E:09": ["Walk / Traveling"],
}

# Figure-family keyword rules: tag -> regexes on the normalized text (label + slug + category)
FIGURE_RULES: list[tuple[str, list[str]]] = [
    ("Cross Body Lead", [r"cross ?body"]),
    ("Dile Que No", [r"dile ?que ?no"]),
    ("Guapea", [r"guapea"]),
    ("Enchufla", [r"en[ck][hl]ufla"]),
    ("Vacilala", [r"vacila"]),
    ("Exhibela", [r"exhibela"]),
    ("Paseala", [r"pasea"]),
    ("Prima", [r"\bprima\b"]),
    ("Setenta", [r"setenta", r"familia del 70", r"^70\b", r"azuquita", r"consorte", r"noventa"]),
    ("Sombrero", [r"sombrero", r"\bcorona", r"juana la cubana"]),
    ("Coca-Cola", [r"coca cola"]),
    ("Dedo", [r"\bdedo\b", r"\bel uno\b", r"\bel dos\b", r"\bel doce\b", r"dedo de lazaro"]),
    ("Siete", [r"\bsiete\b"]),
    ("Copa", [r"\bcopa\b"]),
    ("Ochos", [r"\bochos?\b"]),
    ("Shoulder Catch", [r"shoulder catch"]),
    ("Change of Place", [r"change of place", r"position ?change", r"cambio de posicion"]),
    ("Suave", [r"\bsuave\b"]),
    ("Arch Turn", [r"arch turn"]),
    ("Cradle", [r"cradle"]),
    ("Dishrag", [r"dishrag"]),
    ("Matador", [r"matador"]),
    ("Sweetheart", [r"sweetheart"]),
    ("Windows", [r"windows"]),
    ("Mixmaster", [r"mixmaster"]),
    ("He Goes She Goes", [r"he goes", r"she goes"]),
    ("Hammerlock", [r"hammerlock"]),
    ("Wrap", [r"\bwrap\b"]),
    ("Mariposa", [r"mariposa", r"butterfly"]),
    ("Dip", [r"\bdip\b"]),
    ("New York", [r"new york"]),
    ("Hesitation", [r"hesitation"]),
    ("Spot Turn", [r"spot turn"]),
    ("Free Spin", [r"free spin"]),
    ("Right Turn", [r"right turn", r"outside turn"]),
    ("Left Turn", [r"left turn", r"inside turn"]),
    ("Double / Triple Turn", [r"\b(double|triple)\b.*\bturns?\b", r"triple (inside |outside )?turn",
                              r"\b360\b", r"double double", r"triple trouble", r"multiple back spot"]),
]

# Labels whose comma only separates the names of one figure ("He Goes, She Goes"), not several figures.
NOT_COMBINATION = {"yt:library_of_dance_more:hgs", "take:she-goes", "yt:ekuRErhF_l4:31"}  # OchentaYCuatro = "84"

BUILT_IN_TAKE_LEVEL = {
    "take:basic": "Basic",
    "take:crossbody-lead": "Basic",
    "take:spot-turn": "Basic",
    "take:inside-turn": "Basic",
    "take:she-goes": "Intermediate",
    "take:behind-the-back-spot-turn": "Intermediate",
}

TURN_WORDS = [r"\bturns?\b", r"\bspins?\b", r"\b360\b", r"vuelta", r"enchufla", r"enclufla", r"vacila", r"dile que no",
              r"setenta", r"sombrero", r"coca cola", r"\bprima\b", r"\bsiete\b", r"bayamo", r"\bcorona", r"mariposa",
              r"butterfly", r"dishrag", r"cradle", r"hammerlock", r"wrap", r"pretzel", r"roll", r"loop", r"twister",
              r"twist", r"vortex", r"carrusel", r"sunburst", r"whip", r"texas tommy", r"around the world"]


def style_tags(c: dict) -> list[str]:
    if c["batch"] == "dance_dojo_on1":
        return ["Linear", "On1"]
    if c["batch"] in ("library_of_dance_more", "library_of_dance"):
        return ["Linear"]
    if c["batch"] == "training_84":
        return ["Cuban"]
    if c["batch"] == "salsa_studio":
        return ["Cuban"] if "guapea" in c["slug"].lower() else ["Linear"]
    raise ValueError(f"unknown batch {c['batch']} for {c['id']}")


CUBAN_BASIC = ["basicstep", "dilequeno", "guapea", "positionchange", "enchufla"]


def level_tag(c: dict, text: str, label_text: str | None = None) -> str:
    label_text = text if label_text is None else label_text
    if c["batch"] == "dance_dojo_on1":
        cat = norm(c.get("category")) + " " + text
        if "advanced" in norm(c.get("category")):
            return "Advanced"
        if "intermediate" in norm(c.get("category")):
            return "Intermediate"
        if "beginner" in cat:
            return "Basic"
        return "Intermediate"
    if c["batch"] == "training_84":
        slug = norm(c["slug"]).replace(" ", "")
        cat = norm(c.get("category"))
        if has(text, r"complicad", r"complicand", r"sabore", r"\bsabor\b", r"triple", r"con la familia", r"loco"):
            return "Advanced"
        if any(slug.startswith(b) for b in CUBAN_BASIC) and "doble" not in slug and "y" not in slug[8:]:
            return "Basic"
        if slug in ("vacilala", "vacila"):
            return "Basic"
        return "Intermediate"
    if c["batch"] in ("library_of_dance_more", "library_of_dance"):
        if c["id"] in BUILT_IN_TAKE_LEVEL:
            return BUILT_IN_TAKE_LEVEL[c["id"]]
        if has(text, r"triple", r"chained", r"combo", r"\bdip\b", r"loop de loops") or text.count(",") >= 2:
            return "Advanced"
        if c["id"] == "take:basic" or has(label_text, r"^basic$", r"^basicstep$", r"^crossbody lead$", r"^spot turn$",
               r"^inside turn$", r"^outside turn$", r"^cross body transition$", r"^side breaks$", r"^repeated cross body lead$"):
            return "Basic"
        return "Intermediate"
    if c["batch"] == "salsa_studio":
        return "Basic"
    raise ValueError(c["id"])


def position_tags(c: dict, text: str) -> list[str]:
    out = []
    slug = norm(c["slug"])
    if c["id"] in ("take:basic",):
        return ["Closed Position"]
    if has(text, r"transition") and has(text, r"closed", r"cerrado") or "closed open transition" in slug:
        return ["Closed Position", "Open Position"]
    if (has(text, r"\bclosed\b", r"cerrado")) and not has(text, r"transition"):
        out.append("Closed Position")
    if has(text, r"\bopen\b", r"abierto"):
        out.append("Open Position")
    if has(text, r"cuddle", r"abrazando", r"abrazala", r"embrace"):
        out.append("Cuddle Position")
    return out


def figure_tags(c: dict, text: str) -> list[str]:
    tags = []
    slug = norm(c["slug"]).replace(" ", "")
    if (has(text, r"basic step", r"basic salsa steps", r"basico", r"^basic$", r"^basicstep$") or slug.startswith("basicstep")
            or c["id"] in ("dsl:basicStep", "take:basic")):
        tags.append("Basic Step")
    if c["id"] in ("dsl:koordination", "dsl:cucaracha"):
        tags.append("Basic Step")
    for tag, pats in FIGURE_RULES:
        if has(text, *pats):
            tags.append(tag)
    return tags


def element_tags(c: dict, text: str, figs: list[str]) -> list[str]:
    tags = []
    turn_figs = {"Right Turn", "Left Turn", "Spot Turn", "Double / Triple Turn", "Free Spin", "Arch Turn", "Dile Que No",
                 "Enchufla", "Vacilala", "Setenta", "Sombrero", "Coca-Cola", "Prima", "Siete", "Bayamo", "Dishrag",
                 "Cradle", "Hammerlock", "Mariposa"}
    if has(text, *TURN_WORDS) or turn_figs.intersection(figs):
        tags.append("Turn")
    if has(text, r"behind the back", r"hand change", r"hand switch", r"change the locks"):
        tags.append("Hand Change")
    if has(text, r"\bwalk", r"traveling", r"pasea", r"caminamos", r"arriba abajo", r"down the tracks", r"new york"):
        tags.append("Walk / Traveling")
    if has(text, r"\bbreaks?\b"):
        tags.append("Break")
    if has(text, r"\bhands\b", r"arm spiral", r"juggle", r"j stroke", r"circular hands", r"swing step"):
        tags.append("Armwork / Styling")
    label = c["label"] or ""
    if (has(text, r"combo", r"combination")
            or (c["batch"] == "library_of_dance_more" and "," in label and c["id"] not in NOT_COMBINATION)
            or (c["batch"] == "dance_dojo_on1" and " & " in label and "basic" not in label.split(" - ")[-1].lower())):
        tags.append("Combination")
    if c["batch"] == "training_84" and "transition" not in text:
        slug = c["slug"] or ""
        if c["id"] not in NOT_COMBINATION and (re.search(r"[a-z]Y(?=[A-Z])", slug) or "_and_" in slug or "ConLa" in slug
                                               or " / " in (c["label"] or "")):  # EnchuflaYPaseala, PrimaConLaHermana
            tags.append("Combination")
    return tags


def order_tags(tags: set[str]) -> list[str]:
    idx = {t: i for i, t in enumerate(TAXONOMY)}
    return sorted(tags, key=lambda t: (FACET_ORDER.index(TAXONOMY[t][0]), idx[t]))


def tag_clip(c: dict) -> dict:
    label = c["label"]
    code = c["id"].rsplit(":", 1)[-1]
    if c["batch"] == "library_of_dance_more" and code in LOD_LABEL_FIX:
        label = LOD_LABEL_FIX[code]
    stem = "" if c["batch"] in ("dance_dojo_on1", "library_of_dance_more") else (c["slug"] or "")
    text = norm(" ".join([label or "", stem, c.get("category") or ""]))
    label_text = norm(label or "")
    tags: set[str] = set(style_tags(c))
    tags.add(level_tag(c, text, label_text))
    figs = figure_tags(c, text)
    tags.update(figs)
    tags.update(element_tags(c, text, figs))
    tags.update(position_tags(c, text))
    tags.update(MANUAL.get(c["id"], []))
    # a clip without any figure/element tag still gets the generic movement tag from its name: none expected
    ordered = order_tags(tags)
    facets = OrderedDict((f, [t for t in ordered if TAXONOMY[t][0] == f]) for f in FACET_ORDER)
    facets = OrderedDict((f, v) for f, v in facets.items() if v)
    return OrderedDict([
        ("id", c["id"]), ("kind", c["kind"]), ("batch", c["batch"]), ("author", c["author"]),
        ("label", label), ("category", c.get("category")),
        ("tags", ordered), ("tagIds", [tag_id(t) for t in ordered]), ("facets", facets),
    ])


def build(src: str) -> dict:
    clips = load_catalog(src)
    tagged = [tag_clip(c) for c in clips]
    counts = Counter(t for c in tagged for t in c["tags"])
    taxonomy = OrderedDict()
    for f in FACET_ORDER:
        taxonomy[f] = [OrderedDict([("id", tag_id(n)), ("tag", n), ("description", d), ("count", counts.get(n, 0))])
                       for n, (ff, d) in TAXONOMY.items() if ff == f]
    return OrderedDict([
        ("version", 1),
        ("generator", "generate_tags.py"),
        ("clipCount", len(tagged)),
        ("catalogClipCount", sum(1 for c in tagged if c["kind"] == "youtube")),
        ("facets", FACET_ORDER),
        ("taxonomy", taxonomy),
        ("aliases", OrderedDict(sorted(ALIASES.items()))),
        ("authors", OrderedDict(Counter(c["author"] for c in tagged).most_common())),
        ("clips", OrderedDict((c["id"], c) for c in tagged)),
    ])


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--src", default=os.path.join(HERE, "src"))
    ap.add_argument("--out", default=os.path.join(HERE, "clip_tags.json"))
    a = ap.parse_args()
    data = build(a.src)
    with open(a.out, "w", encoding="utf-8") as f:
        json.dump(data, f, indent=1, ensure_ascii=False)
        f.write("\n")
    print(f"wrote {a.out}: {data['clipCount']} clips ({data['catalogClipCount']} catalog clips)")


if __name__ == "__main__":
    main()
