# --------------- stVSL (Exp2) — Familiarization phase ---------------

# <Task>
# Passive viewing — no response required.
# 144 trials: 2 s grid display + 1 s ISI (empty grid).

# <Design>
# 9 stimuli (of 24) randomly assigned per participant to 3 stimulus sets:
#   P1, P2, P3 — each set = {ST (spatiotemporal), S (spatial-only), T (temporal-only)}

# Spatial pair  (per set) : ST + S   -> shown together, adjacent cells
# Temporal pair (per set) : ST + T   -> ST at cell X in one display,
#                                            T at the SAME cell X in the other display

# Each spatial pair is permanently assigned to one orientation slot (H / V / D) for the
# whole session (randomized once per participant).

# Diagonal orientation direction (tlbr / trbl) is counterbalanced by participant
# ID parity (odd/even), NOT randomized — so across the sample, half the
# participants get tlbr, half get trbl.

# Because the diagonal direction is fixed per participant, only 18 of the 36
# base (H,V,D)-cell configurations are usable
# These 18 configs are each repeated 4 times -> 72 scene-instances -> 144 trials (each scene = 2 consecutive trials ["display 1", "display 2"]).

#   · The 2 "included" orientations: ST+S shown together in one display
#                                      (at cells determined by that pair's
#                                      left/right or anchor/end assignment);
#                                      T shown alone in the OTHER display,
#                                      at the SAME cell ST occupied.
#   · The 1 "excluded" orientation : T shown alone in one display, at the
#                                      cell ST will occupy in the OTHER
#                                      display; ST+S shown together there.
# This always produces one 5-stimulus display (2 completed pairs + 1 lone T) and one 4-stimulus display (1 completed pair + 2 lone T's) per scene

# Counterbalancing:
#   · "Excluded" orientation across the 72 scene-instances: H/V/D, 24 each.
#   · two_pair_first (T/F): whether display 1 is the 5-stimulus display
#     (2 completed pairs + 1 lone T) or the 4-stimulus display (1 completed
#     pair + 2 lone T's) — 36/36 across the 72 scene-instances.
#   · ST-first vs T-first order, per set: 36/36 across its 72 appearances
#     (a direct consequence of crossing excluded-orientation with two_pair_first).
#   · Within each orientation-set, ST/S left-right (or anchor/end)
#     position ("reversed") is balanced 36/36 across its 72 appearances.

# Pair -> orientation (H/V/D) mapping is fixed once per participant.
# Scene presentation order: constrained random shuffle of the 72
#                           scene-instances (18 configs x 4 reps) such that the same config
#                           never repeats within SCENE_MIN_GAP scene-instances of its previous
#                           occurrence (default gap = 4; adjust the constant to change this).

# Each of the 9 stimuli (as ST / S / T) appears exactly 72 times across the 144 trials.

# <Colour>
# Every stimulus is drawn in one of 6 colours.
#   · Within a scene, the ST-T pair of each set is drawn in one colour. Because
#     ST occupies cell X in one display and T occupies the SAME cell X in the
#     other display, the colour persists at that cell across the two displays
#     while the shape changes.
#   · The 3 S stimuli take the remaining 3 colours. Each S appears in only one
#     of the two displays, so S colours do not persist.
#   · The 6 roles (P1/P2/P3 x {ST-T, S}) are mapped onto the 6 colours by a
#     bijection redrawn every scene, so colour is not a stable property of a
#     shape. Across the 72 scenes each role takes each colour exactly 12 times,
#     no role keeps its colour from one scene to the next, and every colour is
#     drawn 108 times in total.
#   · The familiarity test is run in black.

# Colour specification: six colours in CIE L*a*b* such that all six are
# equidistant from the white background (CIEDE2000 = 40) and adjacent colours
# around the hue circle are equidistant from one another. Chroma is maximised
# within those constraints, so lightness (L* ~ 52-63) and chroma (C* ~ 27-103)
# vary across hues; the colours are not equiluminant. The starting hue is
# randomised per participant.

# <Grid>
# 3x3 grid, 13.7 deg x 13.7 deg (Fiser & Aslin, 2001)
# Each shape: max 2.29 deg, width = height (= half of cell extent)

# <Stimulus files>
# STIMS_DIR holds white silhouettes on a transparent background (RGBA PNG).
# A black texture cannot be tinted, so the masters have to be white.

# --------------- Import ---------------

from psychopy import gui, core, visual, event
from psychopy.hardware import keyboard
import random
import os
import re
import sys
import math
import pandas as pd
from PIL import Image
from datetime import datetime
from collections import Counter

# --------------- Constants ---------------

STIMS_DIR       = 'Stims_white'
STIMS_EXT       = '.png'
N_ALL_STIMS     = 24
N_USED_STIMS    = 9            # 3 sets x 3 roles (ST, S, T)
N_SETS      = 3

GRID_DEG        = 13.7
CELL_DEG        = GRID_DEG / 3
SHAPE_DEG       = 2.29

STIM_DUR        = 2.0
ISI_DUR         = 1.0
QUIT_KEY        = 'f8'
SKIP_KEY        = 'f9'

ORIENTATIONS    = ['H', 'V', 'D']
N_CONFIGS       = 18
N_REPS          = 4
N_SCENES        = N_CONFIGS * N_REPS          # 72
N_TRIALS        = N_SCENES * 2                # 144

SEGMENT_SIZE    = 24
ACTIVE_SEGS     = [1, 2, 3, 4]

SCENE_MIN_GAP   = 2     # same config cannot reappear within +-2 scenes
SCENE_GEN_MAX_ATTEMPTS = 5000

FT_STIM_DUR     = 2.0
FT_ISI_DUR      = 1.0
FT_PAIR_ISI     = 2.0    # ISI between the two pairs being compared in a FT trial
FT_SHUFFLE_MAX_ATTEMPTS = 50000

ALL_CELLS       = [(r, c) for r in range(3) for c in range(3)]

N_COLOURS         = 6
BG_LSTAR          = 100.0   # white window background, as CIE L*
COLOUR_DE_TO_BG   = 40.0    # CIEDE2000 distance from the background
CONTOUR_STEP_DEG  = 3.0
CONTOUR_L_MIN     = 30.0
CONTOUR_L_MAX     = 95.0
CONTOUR_L_STEP    = 1.0
COLOUR_PLAN_MAX_ATTEMPTS = 200

# --------------- Colour: CIE L*a*b* -> sRGB, CIEDE2000 ---------------

_SRGB_M = ((3.240969941904521, -1.537383177570093, -0.498610760293),
           (-0.96924363628087,  1.87596750150772,   0.041555057407175),
           (0.055630079696993, -0.20397695888897,   1.056971514242878))


def _gamma(c):
    """Linear light -> sRGB. None when the value is out of gamut."""
    if c < -1e-9 or c > 1 + 1e-9:
        return None
    c = 0.0 if c < 0 else (1.0 if c > 1 else c)
    return 12.92 * c if c <= 0.0031308 else 1.055 * c ** (1 / 2.4) - 0.055


def lab_to_rgb255(L, a, b):
    """CIE L*a*b* (D65) -> sRGB 0-255. None if outside sRGB."""
    fy = (L + 16) / 116.0
    fx = fy + a / 500.0
    fz = fy - b / 200.0

    def f(t):
        t3 = t * t * t
        return t3 if t3 > 0.008856 else (t - 16 / 116.0) / 7.787

    X, Y, Z = f(fx) * 0.95047, f(fy), f(fz) * 1.08883
    out = []
    for m in _SRGB_M:
        v = _gamma(m[0] * X + m[1] * Y + m[2] * Z)
        if v is None:
            return None
        out.append(int(round(v * 255)))
    return tuple(out)


def delta_e2000(L1, a1, b1, L2, a2, b2):
    """CIEDE2000 colour difference."""
    C1 = math.hypot(a1, b1)
    C2 = math.hypot(a2, b2)
    Cb = (C1 + C2) / 2.0
    Cb7 = Cb ** 7
    G = 0.5 * (1 - math.sqrt(Cb7 / (Cb7 + 6103515625.0)))
    a1p, a2p = (1 + G) * a1, (1 + G) * a2
    C1p, C2p = math.hypot(a1p, b1), math.hypot(a2p, b2)
    h1p = math.degrees(math.atan2(b1, a1p)) % 360.0
    h2p = math.degrees(math.atan2(b2, a2p)) % 360.0

    dLp = L2 - L1
    dCp = C2p - C1p
    dh = h2p - h1p
    if abs(dh) > 180:
        dh -= 360.0 if dh > 0 else -360.0
    dHp = 2 * math.sqrt(C1p * C2p) * math.sin(math.radians(dh) / 2)

    Lb = (L1 + L2) / 2.0
    Cbp = (C1p + C2p) / 2.0
    hs = h1p + h2p
    if abs(h1p - h2p) <= 180:
        hbp = hs / 2.0
    else:
        hbp = (hs + 360) / 2.0 if hs < 360 else (hs - 360) / 2.0

    T = (1 - 0.17 * math.cos(math.radians(hbp - 30))
           + 0.24 * math.cos(math.radians(2 * hbp))
           + 0.32 * math.cos(math.radians(3 * hbp + 6))
           - 0.20 * math.cos(math.radians(4 * hbp - 63)))
    Cbp7 = Cbp ** 7
    Sl = 1 + (0.015 * (Lb - 50) ** 2) / math.sqrt(20 + (Lb - 50) ** 2)
    Sc = 1 + 0.045 * Cbp
    Sh = 1 + 0.015 * Cbp * T
    Rt = (-math.sin(math.radians(2 * (30 * math.exp(-(((hbp - 275) / 25.0) ** 2)))))
          * (2 * math.sqrt(Cbp7 / (Cbp7 + 6103515625.0))))

    return math.sqrt((dLp / Sl) ** 2 + (dCp / Sc) ** 2 + (dHp / Sh) ** 2
                     + Rt * (dCp / Sc) * (dHp / Sh))


def _max_chroma(L, hue):
    """Largest in-gamut C* at this lightness and hue."""
    ca, sa = math.cos(math.radians(hue)), math.sin(math.radians(hue))
    lo, hi = 0.0, 180.0
    for _ in range(26):
        m = (lo + hi) / 2
        if lab_to_rgb255(L, m * ca, m * sa):
            lo = m
        else:
            hi = m
    return lo


def _contour_point(hue):
    """
    For one hue, the in-gamut (L*, C*) whose CIEDE2000 distance from the
    background equals COLOUR_DE_TO_BG, with chroma as high as possible.
    """
    ca, sa = math.cos(math.radians(hue)), math.sin(math.radians(hue))
    best_L, best_C = None, 0.0
    L = CONTOUR_L_MIN
    while L <= CONTOUR_L_MAX:
        Cmax = _max_chroma(L, hue)
        if Cmax > 0:
            de = lambda C: delta_e2000(BG_LSTAR, 0.0, 0.0, L, C * ca, C * sa)
            if de(Cmax) >= COLOUR_DE_TO_BG:
                lo, hi = 0.0, Cmax
                for _ in range(26):
                    m = (lo + hi) / 2
                    if de(m) < COLOUR_DE_TO_BG:
                        lo = m
                    else:
                        hi = m
                C = (lo + hi) / 2
                if C > best_C:
                    best_L, best_C = L, C
        L += CONTOUR_L_STEP
    if best_L is None:
        raise ValueError(f'No in-gamut colour at hue {hue} with '
                         f'dE00 = {COLOUR_DE_TO_BG} from the background.')
    return best_L, best_C


def build_contour():
    """Lookup table of (L*, C*) around the iso-dE00 contour."""
    return {int(h): _contour_point(float(h))
            for h in range(0, 360, int(CONTOUR_STEP_DEG))}


def _contour_lab(hue, contour):
    """Interpolate the contour and return (L*, a*, b*) for an arbitrary hue."""
    hue %= 360.0
    step = int(CONTOUR_STEP_DEG)
    k0 = int(hue // step) * step
    k1 = (k0 + step) % 360
    t = (hue - k0) / float(step)
    L = contour[k0][0] * (1 - t) + contour[k1][0] * t
    C = contour[k0][1] * (1 - t) + contour[k1][1] * t
    return (L, C * math.cos(math.radians(hue)), C * math.sin(math.radians(hue))), L, C


def make_palette(contour, hue_base=None):
    """
    Six colours on the iso-dE00 contour whose adjacent CIEDE2000 differences
    are all equal. Starting hue is random unless given.

    Returns (hue_base, hues, rgb_list, hex_list, lab_list, de_adjacent).
    """
    if hue_base is None:
        hue_base = random.uniform(0.0, 360.0)

    def step_to(h, d):
        lo, hi = h, h + 180.0
        for _ in range(45):
            m = (lo + hi) / 2
            if delta_e2000(*_contour_lab(h, contour)[0],
                           *_contour_lab(m, contour)[0]) < d:
                lo = m
            else:
                hi = m
        return (lo + hi) / 2

    # Per-step dE that makes six steps close the circle exactly.
    lo, hi = 3.0, 90.0
    for _ in range(45):
        d = (lo + hi) / 2
        h = hue_base
        for _ in range(N_COLOURS):
            h = step_to(h, d)
        if h - hue_base < 360.0:
            lo = d
        else:
            hi = d
    de_adj = (lo + hi) / 2

    hues = [hue_base]
    for _ in range(N_COLOURS - 1):
        hues.append(step_to(hues[-1], de_adj))

    labs, rgbs = [], []
    for h in hues:
        lab, _, _ = _contour_lab(h, contour)
        rgb = lab_to_rgb255(*lab)
        if rgb is None:
            L, a, b = lab
            for shrink in (0.99, 0.98, 0.96, 0.94):
                rgb = lab_to_rgb255(L, a * shrink, b * shrink)
                if rgb:
                    break
        labs.append(lab)
        rgbs.append(rgb)

    hexes = ['#%02X%02X%02X' % c for c in rgbs]
    return hue_base, hues, rgbs, hexes, labs, de_adj

# --------------- Colour: per-scene counterbalancing ---------------

ROLE_KEYS = ([(pid, 'STT') for pid in ['P1', 'P2', 'P3']] +
             [(pid, 'S')   for pid in ['P1', 'P2', 'P3']])


def _match_one_scene(remaining, previous):
    """One bijection role -> colour, respecting quotas and the no-repeat rule."""
    order = ROLE_KEYS[:]
    random.shuffle(order)
    assign, used = {}, set()

    def rec(i):
        if i == len(order):
            return True
        role = order[i]
        cands = [c for c in range(N_COLOURS)
                 if remaining[role][c] > 0 and c not in used
                 and not (previous is not None and previous[role] == c)]
        random.shuffle(cands)
        cands.sort(key=lambda c: -remaining[role][c])
        for c in cands:
            assign[role] = c
            used.add(c)
            if rec(i + 1):
                return True
            used.discard(c)
            del assign[role]
        return False

    return assign if rec(0) else None


def build_colour_plan(n_scenes=N_SCENES, max_attempts=COLOUR_PLAN_MAX_ATTEMPTS):
    """
    One bijection role -> colour per scene, such that each role takes each
    colour n_scenes / N_COLOURS times and no role repeats its colour in
    consecutive scenes.
    """
    reps = n_scenes // N_COLOURS
    for _ in range(max_attempts):
        remaining = {role: {c: reps for c in range(N_COLOURS)} for role in ROLE_KEYS}
        plan, previous, ok = [], None, True
        for _scene in range(n_scenes):
            assign = _match_one_scene(remaining, previous)
            if assign is None:
                ok = False
                break
            for role, c in assign.items():
                remaining[role][c] -= 1
            plan.append(assign)
            previous = assign
        if ok:
            return plan
    raise ValueError(f'Could not build a colour plan after {max_attempts} attempts.')

# --------------- Participant Information ---------------

def get_subj_info():
    dlg = gui.Dlg(title='stVSL_Exp2', pos=(200, 400))
    dlg.addText('Participant Information', color='Blue')
    dlg.addField('Subject Code:')
    dlg.addField('Age:')
    dlg.addField('Gender:', choices=['female', 'male'])
    info = dlg.show()
    if dlg.OK:
        return info
    else:
        core.quit()


def get_participant_assignment(sub_code):
    """
    Decompose the participant's ID into 3 independent bits, giving a
    fully crossed 2x2x2 counterbalancing scheme across every 8 consecutive
    participant numbers:

      bit0 (num % 2)        -> diagonal direction   : 0='trbl', 1='tlbr'
      bit1 ((num//2) % 2)   -> familiarity-test task : 0='A',    1='B'
      bit2 ((num//4) % 2)   -> TaskA subtask order    : 0='spatial_first',
                                                         1='temporal_first'
                                (irrelevant when task_type=='B')
    """
    digits = re.findall(r'\d+', sub_code)
    if digits:
        num = int(digits[-1])
    else:
        num = sum(ord(ch) for ch in sub_code)

    d1_dir        = 'tlbr' if num % 2 == 1 else 'trbl'
    task_type     = 'A' if (num // 2) % 2 == 0 else 'B'
    subtask_order = 'spatial_first' if (num // 4) % 2 == 0 else 'temporal_first'

    return {
        'num': num,
        'd1_dir': d1_dir,
        'task_type': task_type,
        'subtask_order': subtask_order,
    }

# --------------- Display Setup ---------------

def setup_display():
    win = visual.Window(
        [1920, 1080],
        fullscr=True,
        color=(1, 1, 1),
        monitor='testMonitor',
        units='deg'
    )
    win.mouseVisible = False
    return win

# --------------- Stimulus Assignment ---------------

def assign_stimuli():
    """
    Randomly select 9 of 24 stimuli and assign to 3 sets:
      P1, P2, P3 -> {'ST': id, 'S': id, 'T': id}
    """
    all_ids = list(range(1, N_ALL_STIMS + 1))
    random.shuffle(all_ids)
    used = all_ids[:N_USED_STIMS]

    st_ids = used[0:3]
    s_ids  = used[3:6]
    t_ids  = used[6:9]

    pairs_dict = {}
    for i, pid in enumerate(['P1', 'P2', 'P3']):
        pairs_dict[pid] = {'ST': st_ids[i], 'S': s_ids[i], 'T': t_ids[i]}
    return pairs_dict


def assign_pair_orientation(pairs_dict):
    """
    Fix, once per participant, which set's spatial pair (P1/P2/P3's ST+S)
    occupies which orientation slot (H/V/D) for the whole session.
    T (the set's temporal-only stimulus) has no cells of its own — it always
    appears at that same slot's ST cell, in whichever display ST is absent.

    Returns
    -------
    orient_to_pair : {'H': 'P1', 'V': 'P3', 'D': 'P2'}  (example)
    pair_to_orient : {'P1': 'H', 'P3': 'V', 'P2': 'D'}
    """
    pair_ids = list(pairs_dict.keys())
    random.shuffle(pair_ids)
    orient_to_pair = dict(zip(ORIENTATIONS, pair_ids))
    pair_to_orient = {v: k for k, v in orient_to_pair.items()}
    return orient_to_pair, pair_to_orient

# --------------- Display Configuration Enumeration (18 configs) ---------------

def enumerate_display_configs(d1_dir):
    """
    Enumerate the 18 valid (H_cells, V_cells, D_cells) configurations in a
    3x3 grid whose diagonal direction matches d1_dir ('tlbr' or 'trbl').

    Validity constraints:
      1. All 6 cells distinct.
      2. Each pair orthogonally adjacent (4-connectivity) to at least one
         other pair.
    """
    h_positions = [((r, c), (r, c + 1)) for r in range(3) for c in range(2)]
    v_positions = [((r, c), (r + 1, c)) for r in range(2) for c in range(3)]
    d_positions = (
        [('tlbr', (r, c), (r + 1, c + 1)) for r in range(2) for c in range(2)] +
        [('trbl', (r, c), (r + 1, c - 1)) for r in range(2) for c in range(1, 3)]
    )

    def adj4(c1, c2):
        return abs(c1[0] - c2[0]) + abs(c1[1] - c2[1]) == 1

    def pair_adj(p1, p2):
        return any(adj4(a, b) for a in p1 for b in p2)

    configs = []
    for h in h_positions:
        for v in v_positions:
            for d_dir, d0, d1 in d_positions:
                if d_dir != d1_dir:
                    continue
                d = (d0, d1)
                all_cells = list(h) + list(v) + list(d)
                if len(set(all_cells)) != 6:
                    continue
                pairs = [h, v, d]
                if not all(
                    any(pair_adj(p, pairs[j]) for j in range(3) if j != i)
                    for i, p in enumerate(pairs)
                ):
                    continue
                configs.append({'h_cells': h, 'v_cells': v, 'd_cells': d, 'd_dir': d_dir})

    assert len(configs) == N_CONFIGS, (
        f"Expected {N_CONFIGS} display configs, got {len(configs)}."
    )
    return configs

# --------------- Scene Order (minimum-gap constrained shuffle) ---------------

def build_scene_plan(configs_18, min_gap=SCENE_MIN_GAP, max_attempts=SCENE_GEN_MAX_ATTEMPTS):
    """
    72 scene-instances = 18 configs x 4 reps, ordered so that the same
    config never reappears within `min_gap` scene-instances of its
    previous occurrence (i.e. index difference must be > min_gap).
    """
    items = configs_18 * N_REPS   # 72 items; each config object repeated 4x

    for attempt in range(max_attempts):
        avail = items.copy()
        random.shuffle(avail)
        seq = []
        last_used = {}   # id(config) -> last position used
        ok = True

        for pos in range(len(items)):
            random.shuffle(avail)
            chosen = None
            for cand in avail:
                cid = id(cand)
                if cid not in last_used or (pos - last_used[cid]) > min_gap:
                    chosen = cand
                    break
            if chosen is None:
                ok = False
                break
            seq.append(chosen)
            last_used[id(chosen)] = pos
            avail.remove(chosen)

        if ok:
            assert len(seq) == N_SCENES
            return seq

    raise ValueError(
        f"Could not build a scene order with min_gap={min_gap} after "
        f"{max_attempts} attempts. Try lowering SCENE_MIN_GAP."
    )

# --------------- Counterbalancing Pools ---------------

def build_condition_pool():
    """
    Cross excluded-orientation (H/V/D) with two_pair_first (T/F): 3 x 2 x 12 reps = 72.
    This joint design gives 24/24/24 on the excluded-orientation marginal,
    36/36 on the two_pair_first marginal,
    AND (as a consequence) an exact 36 ST-first / 36 T-first split for each individual set.
    """
    pool = []
    for excl in ORIENTATIONS:
        for two_pair_first in [True, False]:
            pool.extend([(excl, two_pair_first)] * (N_SCENES // (len(ORIENTATIONS) * 2)))
    random.shuffle(pool)
    return pool


def build_reversed_pools():
    """
    For each orientation (i.e. each fixed set), which cell of the pair
    is the ST/anchor cell across its 72 appearances: 36 reversed / 36 not.
    """
    pools = {}
    for orient in ORIENTATIONS:
        pool = [True] * (N_SCENES // 2) + [False] * (N_SCENES // 2)
        random.shuffle(pool)
        pools[orient] = pool
    return pools

# --------------- Trial / Display Construction ---------------

def get_orient_cells(config, orient):
    return {'H': config['h_cells'], 'V': config['v_cells'], 'D': config['d_cells']}[orient]


def build_scene_displays(config, excluded, two_pair_first, orient_to_pair,
                          pairs_dict, reversed_flags, scene_colours):
    """
    Build display 1 and display 2 for one scene-instance.

    First builds two canonical displays regardless of order:
      disp_A (5 stim) : the 2 "included" orientations shown as completed
                         ST+S pairs, + the "excluded" orientation's lone T
      disp_B (4 stim) : the "excluded" orientation shown as a completed
                         ST+S pair, + the 2 "included" orientations' lone T's
    two_pair_first decides whether disp_A or disp_B is display 1:
      True  -> display1 = disp_A (5 stim), display2 = disp_B (4 stim)
      False -> display1 = disp_B (4 stim), display2 = disp_A (5 stim)
    This is what makes ST-first / T-first exactly 36/36 per set when
    two_pair_first is itself balanced 36/36 and crossed with excluded
    orientation.

    scene_colours maps (pair_id, 'STT'|'S') -> colour index for this scene.
    ST and T of a set share the set's 'STT' colour.
    """
    disp_A, disp_B = {}, {}
    meta = {}

    for orient in ORIENTATIONS:
        pid   = orient_to_pair[orient]
        c0, c1 = get_orient_cells(config, orient)
        rev   = reversed_flags[orient]
        st_c, s_c = (c1, c0) if rev else (c0, c1)

        stinfo = pairs_dict[pid]
        c_stt  = scene_colours[(pid, 'STT')]
        c_s    = scene_colours[(pid, 'S')]

        if orient == excluded:
            disp_A[st_c] = {'stim_id': stinfo['T'],  'role': 'T',  'pair_id': pid, 'orient': orient, 'colour': c_stt}
            disp_B[st_c] = {'stim_id': stinfo['ST'], 'role': 'ST', 'pair_id': pid, 'orient': orient, 'colour': c_stt}
            disp_B[s_c]  = {'stim_id': stinfo['S'],  'role': 'S',  'pair_id': pid, 'orient': orient, 'colour': c_s}
        else:
            disp_A[st_c] = {'stim_id': stinfo['ST'], 'role': 'ST', 'pair_id': pid, 'orient': orient, 'colour': c_stt}
            disp_A[s_c]  = {'stim_id': stinfo['S'],  'role': 'S',  'pair_id': pid, 'orient': orient, 'colour': c_s}
            disp_B[st_c] = {'stim_id': stinfo['T'],  'role': 'T',  'pair_id': pid, 'orient': orient, 'colour': c_stt}

        meta[orient] = {'pair_id': pid, 'reversed': rev, 'st_cell': st_c, 's_cell': s_c,
                        'colour_stt': c_stt, 'colour_s': c_s}

    if two_pair_first:
        disp1, disp2 = disp_A, disp_B
    else:
        disp1, disp2 = disp_B, disp_A

    for orient in ORIENTATIONS:
        st_in_disp1 = any(info['role'] == 'ST' and info['orient'] == orient
                          for info in disp1.values())
        meta[orient]['order'] = 'ST_first' if st_in_disp1 else 'T_first'

    return disp1, disp2, meta


def generate_144_trials(configs_18, pairs_dict, orient_to_pair):
    """
    Combine scene plan + counterbalancing pools + colour plan into the final
    list of 144 trial dicts (2 per scene-instance).
    """
    scenes_72      = build_scene_plan(configs_18)
    condition_pool = build_condition_pool()
    reversed_pools = build_reversed_pools()
    colour_plan    = build_colour_plan()

    all_trials = []
    for scene_idx in range(N_SCENES):
        config = scenes_72[scene_idx]
        excluded, two_pair_first = condition_pool[scene_idx]
        reversed_flags = {o: reversed_pools[o][scene_idx] for o in ORIENTATIONS}
        scene_colours  = colour_plan[scene_idx]

        disp1, disp2, meta = build_scene_displays(
            config, excluded, two_pair_first, orient_to_pair, pairs_dict,
            reversed_flags, scene_colours
        )

        for t_num, display in enumerate([disp1, disp2]):
            all_trials.append({
                'scene_idx'      : scene_idx + 1,
                'trial_in_scene' : t_num + 1,
                'excluded_orient': excluded,
                'two_pair_first' : two_pair_first,
                'meta'           : meta,
                'display'        : display,
                'colours'        : scene_colours,
            })

    assert len(all_trials) == N_TRIALS
    return all_trials, colour_plan

# --------------- Grid and Stimulus Display ---------------

def get_cell_pos(row, col):
    x = -GRID_DEG / 2 + CELL_DEG / 2 + col * CELL_DEG
    y =  GRID_DEG / 2 - CELL_DEG / 2 - row * CELL_DEG
    return (x, y)


def create_grid_lines(win):
    lines = []
    for i in range(4):
        y = GRID_DEG / 2 - i * CELL_DEG
        lines.append(visual.Line(win,
            start=(-GRID_DEG / 2, y), end=(GRID_DEG / 2, y),
            lineColor='black', lineWidth=2, units='deg'))
    for i in range(4):
        x = -GRID_DEG / 2 + i * CELL_DEG
        lines.append(visual.Line(win,
            start=(x, -GRID_DEG / 2), end=(x, GRID_DEG / 2),
            lineColor='black', lineWidth=2, units='deg'))
    return lines


def build_stim_images(win, pairs_dict, palette_rgb):
    """
    One ImageStim per (used stimulus x colour), plus a black version for the
    familiarity test. Each variant writes the target RGB into every pixel and
    keeps the master's alpha channel.

    Keys: (stim_id, colour_index) and (stim_id, 'black').
    """
    used = sorted({sid for info in pairs_dict.values() for sid in info.values()})
    imgs = {}
    for sid in used:
        path = os.path.join(STIMS_DIR, f'stim{sid}{STIMS_EXT}')
        if not os.path.exists(path):
            raise FileNotFoundError(f'{path} not found.')
        master = Image.open(path).convert('RGBA')
        alpha = master.split()[3]
        for key, rgb in list(enumerate(palette_rgb)) + [('black', (0, 0, 0))]:
            tinted = Image.new('RGBA', master.size, tuple(rgb) + (0,))
            tinted.putalpha(alpha)
            imgs[(sid, key)] = visual.ImageStim(
                win, image=tinted, size=(SHAPE_DEG, SHAPE_DEG), units='deg')
    return imgs


def draw_grid_and_shapes(win, display, stim_imgs, grid_lines):
    for line in grid_lines:
        line.draw()
    for (row, col), info in display.items():
        img = stim_imgs[(info['stim_id'], info['colour'])]
        img.pos = get_cell_pos(row, col)
        img.draw()
    win.flip()


def draw_isi(win, grid_lines):
    for line in grid_lines:
        line.draw()
    win.flip()

# --------------- Main Task Loop Utilities ---------------

def timed_wait(win, duration):
    clock = core.CountdownTimer(duration)
    while clock.getTime() > 0:
        keys = event.getKeys([QUIT_KEY, SKIP_KEY])
        if QUIT_KEY in keys:
            win.close()
            core.quit()
        if SKIP_KEY in keys:
            return True
        core.wait(0.01, hogCPUperiod=0)
    return False


def show_instruction(win, text):
    msg = visual.TextStim(win,
                          font='NanumSquare',
                          text=text,
                          height=1.2,
                          color='black',
                          wrapWidth=45)
    msg.draw()
    win.flip()
    keys = event.waitKeys(keyList=['space', QUIT_KEY])
    if QUIT_KEY in keys:
        win.close()
        core.quit()

# --------------- Attention Check ---------------

def run_attention_check(win, grid_lines, palette_rgb, n_squares=5):
    """
    Attention-check trial inserted between scenes.
    A prompt appears in the central cell (1,1); n_squares squares appear in
    randomly chosen non-central cells, drawn in n_squares of the participant's
    own colours (sampled without replacement). Display resets every 2 s until
    the participant presses spacebar.
    """
    ALL_NONCENTER = [(r, c) for r in range(3) for c in range(3) if (r, c) != (1, 1)]
    square_colours = random.sample(range(N_COLOURS), n_squares)

    prompt = visual.TextStim(win,
                             text='스페이스바를\n눌러주세요',
                             font='NanumSquare',
                             height=0.7,
                             color='black',
                             pos=get_cell_pos(1, 1),
                             wrapWidth=CELL_DEG * 0.9)

    def draw_check(square_cells):
        for line in grid_lines:
            line.draw()
        for (r, c), ci in zip(square_cells, square_colours):
            rgb = palette_rgb[ci]
            visual.Rect(win,
                        width=SHAPE_DEG,
                        height=SHAPE_DEG,
                        pos=get_cell_pos(r, c),
                        fillColor=rgb,
                        lineColor=rgb,
                        colorSpace='rgb255',
                        units='deg').draw()
        prompt.draw()
        win.flip()

    n_resets = 0
    rt_clock = core.Clock()
    responded = False

    while not responded:
        square_cells = random.sample(ALL_NONCENTER, n_squares)
        draw_check(square_cells)

        cycle_clock = core.CountdownTimer(2.0)
        while cycle_clock.getTime() > 0:
            keys = event.getKeys(keyList=['space', QUIT_KEY])
            if QUIT_KEY in keys:
                win.close()
                core.quit()
            if 'space' in keys:
                rt = rt_clock.getTime()
                responded = True
                break
            core.wait(0.01, hogCPUperiod=0)

        if not responded:
            n_resets += 1
            for line in grid_lines:
                line.draw()
            win.flip()
            event.clearEvents()
            isi_clock = core.CountdownTimer(0.5)
            while isi_clock.getTime() > 0:
                if QUIT_KEY in event.getKeys([QUIT_KEY]):
                    win.close()
                    core.quit()
                core.wait(0.01, hogCPUperiod=0)
            event.clearEvents()

    return {'n_resets': n_resets, 'rt': round(rt, 4),
            'square_colours': '|'.join(str(c) for c in square_colours)}

# --------------- Familiarization Runner ---------------

def run_familiarization(win, all_trials, stim_imgs, grid_lines, palette_rgb,
                        sub_code, timestamp):
    """
    Run all 144 familiarization trials.
    Each trial: 2 s display -> 1 s ISI (empty grid visible throughout).
    Attention checks inserted at scene boundaries within active segments.
    """
    results = []
    attn_results = []

    attn_inserts = {}
    for seg_idx in ACTIVE_SEGS:
        start = seg_idx * SEGMENT_SIZE
        end   = start + SEGMENT_SIZE
        boundaries = [i for i in range(start + 1, min(end, len(all_trials)))
                      if all_trials[i - 1]['trial_in_scene'] == 2]
        if boundaries:
            attn_inserts[random.choice(boundaries)] = f'segment_{seg_idx + 1}'

    # 2 checks with 3 squares + 2 checks with 4 squares, randomly assigned
    # across the 4 insertion points (mirrors the 4/5-stimulus display split)
    n_squares_pool = [3, 3, 4, 4]
    random.shuffle(n_squares_pool)
    attn_n_squares = dict(zip(sorted(attn_inserts.keys()), n_squares_pool))

    for t_idx, trial in enumerate(all_trials):
        trial_num = t_idx + 1

        if t_idx in attn_inserts:
            attn_result = run_attention_check(
                win, grid_lines, palette_rgb, n_squares=attn_n_squares[t_idx]
            )
            attn_result['inserted_before_trial'] = trial_num
            attn_result['segment'] = attn_inserts[t_idx]
            attn_result['n_squares'] = attn_n_squares[t_idx]
            attn_results.append(attn_result)
            draw_isi(win, grid_lines)
            timed_wait(win, ISI_DUR)

        draw_grid_and_shapes(win, trial['display'], stim_imgs, grid_lines)
        timed_wait(win, STIM_DUR)
        draw_isi(win, grid_lines)
        timed_wait(win, ISI_DUR)

        cell_log = {f'cell_{r}{c}': None for r in range(3) for c in range(3)}
        for (r, c), info in sorted(trial['display'].items()):
            cell_log[f'cell_{r}{c}'] = (f"stim{info['stim_id']}_{info['role']}_"
                                        f"{info['orient']}_c{info['colour']}")

        meta = trial['meta']
        results.append({
            'trial_num'       : trial_num,
            'scene_idx'       : trial['scene_idx'],
            'trial_in_scene'  : trial['trial_in_scene'],
            'n_stims'         : len(trial['display']),
            'excluded_orient' : trial['excluded_orient'],
            'two_pair_first'  : int(trial['two_pair_first']),
            'H_pair'          : meta['H']['pair_id'],
            'V_pair'          : meta['V']['pair_id'],
            'D_pair'          : meta['D']['pair_id'],
            'H_reversed'      : int(meta['H']['reversed']),
            'V_reversed'      : int(meta['V']['reversed']),
            'D_reversed'      : int(meta['D']['reversed']),
            'H_order'         : meta['H']['order'],
            'V_order'         : meta['V']['order'],
            'D_order'         : meta['D']['order'],
            'H_colour_STT'    : meta['H']['colour_stt'],
            'V_colour_STT'    : meta['V']['colour_stt'],
            'D_colour_STT'    : meta['D']['colour_stt'],
            'H_colour_S'      : meta['H']['colour_s'],
            'V_colour_S'      : meta['V']['colour_s'],
            'D_colour_S'      : meta['D']['colour_s'],
            'stim_pos'        : '|'.join(
                f"stim{info['stim_id']}_{info['role']}_c{info['colour']}@({r},{c})"
                for (r, c), info in sorted(trial['display'].items())
            ),
            **cell_log,
        })

    return results, attn_results

# --------------- Console (design verification) ---------------

def print_stimulus_assignment(pairs_dict, orient_to_pair, d1_dir, id_num,
                              hue_base, palette_hex, palette_labs, de_adj):
    print('\n========================================')
    print(' [1] Stimulus Assignment')
    print('========================================')
    print(f'  Subject numeral (for parity): {id_num}  ->  d1_dir = {d1_dir.upper()}')
    print()
    for pid, info in pairs_dict.items():
        orient = {v: k for k, v in orient_to_pair.items()}[pid]
        print(f'  {pid} (orientation {orient}) : '
              f"ST=stim{info['ST']:2d}  S=stim{info['S']:2d}  T=stim{info['T']:2d}")
    print()
    print(f'  Colour palette (base hue {hue_base:.1f} deg, '
          f'adjacent dE00 = {de_adj:.2f}, dE00 to background = {COLOUR_DE_TO_BG:.0f})')
    for i, (hx, lab) in enumerate(zip(palette_hex, palette_labs)):
        L, a, b = lab
        C = math.hypot(a, b)
        H = math.degrees(math.atan2(b, a)) % 360
        print(f'    colour {i}: {hx}   L*={L:5.1f}  C*={C:5.1f}  h={H:6.1f}')


def print_trial_sequence(all_trials):
    print('\n========================================')
    print(' [2] Trial Sequence')
    print('========================================')
    rows = []
    for i, t in enumerate(all_trials):
        m = t['meta']
        rows.append({
            'trial'   : i + 1,
            'scene'   : t['scene_idx'],
            't_in_s'  : t['trial_in_scene'],
            'n_stims' : len(t['display']),
            'excluded': t['excluded_orient'],
            '2p_1st'  : 'Y' if t['two_pair_first'] else 'N',
            'H'       : m['H']['pair_id'],
            'V'       : m['V']['pair_id'],
            'D'       : m['D']['pair_id'],
            'Hc'      : m['H']['colour_stt'],
            'Vc'      : m['V']['colour_stt'],
            'Dc'      : m['D']['colour_stt'],
            'HcS'     : m['H']['colour_s'],
            'VcS'     : m['V']['colour_s'],
            'DcS'     : m['D']['colour_s'],
        })
    df = pd.DataFrame(rows)
    pd.set_option('display.max_rows', None)
    pd.set_option('display.max_columns', None)
    pd.set_option('display.width', None)
    print(df.to_string(index=False))


def print_design_verification(all_trials, pairs_dict, colour_plan):
    print('\n========================================')
    print(' [3] Design Verification')
    print('========================================')
    ok = True

    print(f'  Total trials  : {len(all_trials)}')
    n_scenes = len(set(t['scene_idx'] for t in all_trials))
    print(f'  Unique scene-instances : {n_scenes}')

    print('\n  -- Display size (target: 72x 5-stim + 72x 4-stim overall; '
          'each scene = one 5 + one 4, split 36/36 by two_pair_first) --')
    overall_sizes = Counter(len(t['display']) for t in all_trials)
    d1_sizes = Counter(len(t['display']) for t in all_trials if t['trial_in_scene'] == 1)
    d2_sizes = Counter(len(t['display']) for t in all_trials if t['trial_in_scene'] == 2)
    print(f'    overall  : {dict(overall_sizes)}  (expect {{5: 72, 4: 72}})')
    print(f'    display 1: {dict(d1_sizes)}  (expect {{5: 36, 4: 36}})')
    print(f'    display 2: {dict(d2_sizes)}  (expect {{4: 36, 5: 36}})')
    if overall_sizes != Counter({5: 72, 4: 72}):
        ok = False
    for scene_i in range(1, N_SCENES + 1):
        pair_sizes = sorted(len(t['display']) for t in all_trials if t['scene_idx'] == scene_i)
        if pair_sizes != [4, 5]:
            print(f'    FAIL scene {scene_i}: sizes {pair_sizes}, expected [4,5]')
            ok = False

    excl_counts = Counter(t['excluded_orient'] for t in all_trials if t['trial_in_scene'] == 1)
    print('\n  -- Excluded orientation count (target: 24 each) --')
    for o in ORIENTATIONS:
        cnt = excl_counts.get(o, 0)
        mark = 'OK' if cnt == 24 else 'FAIL expected 24'
        print(f'    {o}: {cnt}  {mark}')
        if cnt != 24: ok = False

    tpf_counts = Counter(t['two_pair_first'] for t in all_trials if t['trial_in_scene'] == 1)
    print('\n  -- two_pair_first count (target: 36/36) --')
    for val, label in [(True, 'display1=5stim'), (False, 'display1=4stim')]:
        cnt = tpf_counts.get(val, 0)
        mark = 'OK' if cnt == 36 else 'FAIL expected 36'
        print(f'    {label}: {cnt}  {mark}')
        if cnt != 36: ok = False

    print('\n  -- ST-first / T-first count per set (target: 36/36) --')
    for o in ORIENTATIONS:
        order_counts = Counter(t['meta'][o]['order'] for t in all_trials if t['trial_in_scene'] == 1)
        mark = 'OK' if order_counts.get('ST_first', 0) == 36 and order_counts.get('T_first', 0) == 36 else 'FAIL'
        print(f'    {o}: {dict(order_counts)}  {mark}')
        if not (order_counts.get('ST_first', 0) == 36 and order_counts.get('T_first', 0) == 36):
            ok = False

    print('\n  -- ST/S reversed count per orientation (target: 36/36) --')
    for o in ORIENTATIONS:
        rev_counts = Counter(t['meta'][o]['reversed'] for t in all_trials if t['trial_in_scene'] == 1)
        mark = 'OK' if rev_counts.get(True, 0) == 36 and rev_counts.get(False, 0) == 36 else 'FAIL'
        print(f'    {o}: {dict(rev_counts)}  {mark}')
        if not (rev_counts.get(True, 0) == 36 and rev_counts.get(False, 0) == 36):
            ok = False

    print('\n  -- Stimulus role appearance count (target: 72 each) --')
    role_counts = Counter()
    for t in all_trials:
        for (r, c), info in t['display'].items():
            role_counts[(info['pair_id'], info['role'])] += 1
    for pid, info in pairs_dict.items():
        for role in ['ST', 'S', 'T']:
            cnt = role_counts.get((pid, role), 0)
            mark = 'OK' if cnt == 72 else 'FAIL expected 72'
            print(f'    {pid} {role}: {cnt}  {mark}')
            if cnt != 72: ok = False

    reps = N_SCENES // N_COLOURS
    print(f'\n  -- Colour: each role takes each colour (target: {reps} each) --')
    cc = Counter((role, assign[role]) for assign in colour_plan for role in ROLE_KEYS)
    bad = [(k, v) for k, v in cc.items() if v != reps]
    print(f'    {len(cc)} role x colour cells, counts '
          f'{sorted(set(cc.values()))}  {"OK" if not bad and len(cc) == 36 else "FAIL"}')
    if bad or len(cc) != 36: ok = False

    print('\n  -- Colour: one bijection per scene (no duplicate colour in a scene) --')
    bij = all(len(set(a.values())) == N_COLOURS for a in colour_plan)
    print(f'    {"OK" if bij else "FAIL"}')
    if not bij: ok = False

    print('\n  -- Colour: no role keeps its colour across a scene boundary --')
    norep = all(all(colour_plan[i][r] != colour_plan[i + 1][r] for r in ROLE_KEYS)
                for i in range(len(colour_plan) - 1))
    print(f'    {"OK" if norep else "FAIL"}')
    if not norep: ok = False

    print('\n  -- Colour: total presentations per colour (target: 108 each) --')
    pres = Counter()
    for t in all_trials:
        for info in t['display'].values():
            pres[info['colour']] += 1
    print(f'    {dict(sorted(pres.items()))}  '
          f'{"OK" if set(pres.values()) == {108} else "FAIL expected 108 each"}')
    if set(pres.values()) != {108}: ok = False

    print('\n  -- Colour: ST and T of a set share a colour within every scene --')
    share = True
    for t in all_trials:
        for info in t['display'].values():
            expected = t['colours'][(info['pair_id'],
                                     'S' if info['role'] == 'S' else 'STT')]
            if info['colour'] != expected:
                share = False
    print(f'    {"OK" if share else "FAIL"}')
    if not share: ok = False

    print(f'\n  -- Scene min-gap (target: > {SCENE_MIN_GAP} scene-instances between repeats of same config) --')
    print('    Guaranteed by construction in build_scene_plan (greedy + retry-until-valid).')

    print(f'\n  Overall: {"ALL CHECKS PASSED" if ok else "SOME CHECKS FAILED"}')
    print('========================================')
    return ok

# --------------- Break ---------------

def show_break(win, duration_s=180):
    """Show countdown timer for the inter-phase break; returns when time is up."""
    clock = core.CountdownTimer(duration_s)
    while clock.getTime() > 0:
        remaining = max(0, clock.getTime())
        mins = int(remaining) // 60
        secs = int(remaining) % 60
        msg = visual.TextStim(win,
                              font='NanumSquare',
                              text=f'잠시 휴식을 취해주세요.\n\n'
                                   f'3분 후 다음 과제가 시작됩니다.\n\n\n'
                                   f'남은 시간  {mins}:{secs:02d}',
                              height=1.2, color='black', wrapWidth=40)
        msg.draw()
        win.flip()
        keys = event.getKeys([QUIT_KEY, SKIP_KEY])
        if QUIT_KEY in keys:
            win.close()
            core.quit()
        if SKIP_KEY in keys:
            break
        core.wait(0.1, hogCPUperiod=0)


def create_fixation(win):
    return visual.ShapeStim(
        win,
        vertices=((0, -0.5), (0, 0.5), (0, 0), (-0.5, 0), (0.5, 0)),
        lineWidth=3, closeShape=False, lineColor='black'
    )


def draw_ft_blank(win):
    """Plain blank screen (no fixation cross) used for the ISI before the
    1st pair of an FT trial. Background color is set on window creation."""
    win.flip()

# --------------- Familiarity Test — trial generation ---------------
#
# The familiarity test is run entirely in black (FT_COLOUR).
#
# All 3 FT subtasks (spatial / temporal / indirect-association) share the
# same underlying comparison structure: for each set P_i, the "true" pair
# is P_i's own (role_a, role_b); the "foil" pair cross-combines role_a from
# the NEXT set and role_b from the set after that (cyclic, mod 3). Each of
# the 3 true-pairs is shown in both internal orders (normal / reversed),
# giving 6 trials total. A subtask uses the 6 stimuli that carry its two
# roles, and each of them appears exactly 4 times across the 6 trials.
#
#   spatial  subtask : role_a='ST', role_b='S'
#   temporal subtask : role_a='ST', role_b='T'
#   indirect task     : role_a='S',  role_b='T'

FT_COLOUR = 'black'


def build_ft_trials(pairs_dict, role_a, role_b):
    """
    Build the 6 true-vs-foil FT trials for one subtask. Returns a list of 6
    trial dicts:
      {'true_pair', 'reversed', 'true_stims': (s1,s2), 'foil_stims': (s1,s2)}
    """
    set_ids = ['P1', 'P2', 'P3']

    def next_set(i, k):
        return set_ids[(set_ids.index(i) + k) % 3]

    trials = []
    for pid in set_ids:
        true_a = pairs_dict[pid][role_a]
        true_b = pairs_dict[pid][role_b]
        foil_set_a = next_set(pid, 1)
        foil_set_b = next_set(pid, 2)
        foil_a = pairs_dict[foil_set_a][role_a]
        foil_b = pairs_dict[foil_set_b][role_b]

        for rev in [False, True]:
            t1, t2 = (true_b, true_a) if rev else (true_a, true_b)
            f1, f2 = (foil_b, foil_a) if rev else (foil_a, foil_b)
            trials.append({
                'true_pair'  : pid,
                'reversed'   : rev,
                'true_stims' : (t1, t2),
                'foil_stims' : (f1, f2),
                'foil_sets'  : (foil_set_a, foil_set_b),
            })

    return trials


def order_ft_trials(trials):
    """
    Shuffle 6 trials so that no two consecutive trials share the same
    true_pair, and assign true-first / foil-first presentation order with
    a 3/3 balance.
    """
    for _ in range(FT_SHUFFLE_MAX_ATTEMPTS):
        random.shuffle(trials)
        if all(trials[i]['true_pair'] != trials[i + 1]['true_pair']
               for i in range(len(trials) - 1)):
            break
    else:
        print('[Warning] FT shuffle: could not satisfy adjacency constraint '
              f'after {FT_SHUFFLE_MAX_ATTEMPTS} attempts.')

    true_first_flags = [True] * 3 + [False] * 3
    random.shuffle(true_first_flags)
    for t, tf in zip(trials, true_first_flags):
        if tf:
            t['first_stims'], t['second_stims'] = t['true_stims'], t['foil_stims']
            t['first_cond'],  t['second_cond']  = 'true', 'foil'
        else:
            t['first_stims'], t['second_stims'] = t['foil_stims'], t['true_stims']
            t['first_cond'],  t['second_cond']  = 'foil', 'true'

    return trials

# --------------- Familiarity Test — spatial subtask display ---------------

def get_spatial_test_positions(orient, d1_dir):
    """
    Return (pos1, pos2) in degrees for the two side-by-side test cells,
    centered on screen, based on the TRUE pair's assigned orientation
    (H/V/D) — used for both the true pair and the foil pair, since only
    the true pair's orientation has any meaning as a physical layout.
    """
    half = CELL_DEG / 2

    if orient == 'H':
        return (-half, 0), (half, 0)             # left, right
    if orient == 'V':
        return (0, half), (0, -half)              # top, bottom

    # Diagonal — use the participant's own diagonal direction
    if d1_dir == 'tlbr':
        return (-half, half), (half, -half)       # top-left, bottom-right
    else:
        return (half, half), (-half, -half)       # top-right, bottom-left


def draw_test_pair(win, stim_imgs, stim1_id, stim2_id, pos1, pos2):
    """Draw two cell borders and shapes side by side, then flip."""
    for pos in [pos1, pos2]:
        visual.Rect(win, width=CELL_DEG, height=CELL_DEG,
                    pos=pos, lineColor='black', fillColor=None,
                    lineWidth=2, units='deg').draw()
    img1 = stim_imgs[(stim1_id, FT_COLOUR)]
    img2 = stim_imgs[(stim2_id, FT_COLOUR)]
    img1.pos = pos1
    img2.pos = pos2
    img1.draw()
    img2.draw()
    win.flip()


def run_spatial_ft(win, trials, stim_imgs, pair_to_orient, d1_dir, fixation):
    """
    Spatial-regularity FT (side-by-side):
      1st pair (2s) -> fixation (1s) -> 2nd pair (2s) -> response (1/2)
    ISI before the 1st pair is a blank screen; only the ISI between the
    1st and 2nd pair shows the fixation cross.
    """
    results = []
    draw_ft_blank(win)
    timed_wait(win, FT_ISI_DUR)

    for t_idx, trial in enumerate(trials):
        orient = pair_to_orient[trial['true_pair']]
        pos1, pos2 = get_spatial_test_positions(orient, d1_dir)

        fs1, fs2 = trial['first_stims']
        ss1, ss2 = trial['second_stims']

        draw_test_pair(win, stim_imgs, fs1, fs2, pos1, pos2)
        timed_wait(win, FT_STIM_DUR)

        fixation.draw(); win.flip()
        timed_wait(win, FT_ISI_DUR)

        draw_test_pair(win, stim_imgs, ss1, ss2, pos1, pos2)
        timed_wait(win, FT_STIM_DUR)

        response, rt_val = collect_ft_response(win)
        chosen_cond = trial['first_cond'] if response == '1' else trial['second_cond']
        core.wait(0.5)

        draw_ft_blank(win)
        timed_wait(win, FT_ISI_DUR)

        results.append({
            'trial_num'   : t_idx + 1,
            'true_pair'   : trial['true_pair'],
            'reversed'    : int(trial['reversed']),
            'first_cond'  : trial['first_cond'],
            'second_cond' : trial['second_cond'],
            'first_stims' : f"stim{fs1}|stim{fs2}",
            'second_stims': f"stim{ss1}|stim{ss2}",
            'response'    : response,
            'chosen_cond' : chosen_cond,
            'rt'          : round(rt_val, 4),
        })

    return results

# --------------- Familiarity Test — sequential display (temporal + indirect) ---------------

def draw_ft_single_stim(win, stim_img):
    """Draw a single stimulus in the center cell for a sequential FT display."""
    visual.Rect(win, width=CELL_DEG, height=CELL_DEG,
                pos=(0, 0), lineColor='black', fillColor=None,
                lineWidth=2, units='deg').draw()
    stim_img.pos  = (0, 0)
    stim_img.size = (SHAPE_DEG, SHAPE_DEG)
    stim_img.draw()
    win.flip()


def draw_ft_empty_center(win):
    visual.Rect(win, width=CELL_DEG, height=CELL_DEG,
                pos=(0, 0), lineColor='black', fillColor=None,
                lineWidth=2, units='deg').draw()
    win.flip()


def collect_ft_response(win):
    """Show '1 또는 2' prompt and collect a timed 1/2 response."""
    visual.TextStim(win, font='NanumSquare', text='1 또는 2',
                    height=1.2, color='black', wrapWidth=30).draw()
    win.flip()
    event.clearEvents()

    rt_clock = core.Clock()
    response = None
    rt_val = None
    while response is None:
        keys = event.getKeys(keyList=['1', '2', QUIT_KEY], timeStamped=rt_clock)
        for key, rt in keys:
            if key == QUIT_KEY:
                win.close()
                core.quit()
            if key in ['1', '2'] and response is None:
                response = key
                rt_val = rt
    return response, rt_val


def run_sequential_ft(win, trials, stim_imgs, fixation):
    """
    Sequential-display FT (center cell) — used for BOTH the temporal-regularity
    subtask and the indirect-association task:
      stim1 (2s) -> ISI (1s) -> stim2 (2s)   [first pair]
      FT_PAIR_ISI (2s)
      stim3 (2s) -> ISI (1s) -> stim4 (2s)   [second pair]
      response (1/2)
    ISI before the 1st pair is a blank screen; only the ISI between the
    1st and 2nd pair shows the fixation cross.
    """
    results = []
    draw_ft_blank(win)
    timed_wait(win, FT_ISI_DUR)

    for t_idx, trial in enumerate(trials):
        fs1, fs2 = trial['first_stims']
        ss1, ss2 = trial['second_stims']

        draw_ft_single_stim(win, stim_imgs[(fs1, FT_COLOUR)])
        timed_wait(win, FT_STIM_DUR)
        draw_ft_empty_center(win)
        timed_wait(win, FT_ISI_DUR)
        draw_ft_single_stim(win, stim_imgs[(fs2, FT_COLOUR)])
        timed_wait(win, FT_STIM_DUR)

        fixation.draw(); win.flip()
        timed_wait(win, FT_PAIR_ISI)

        draw_ft_single_stim(win, stim_imgs[(ss1, FT_COLOUR)])
        timed_wait(win, FT_STIM_DUR)
        draw_ft_empty_center(win)
        timed_wait(win, FT_ISI_DUR)
        draw_ft_single_stim(win, stim_imgs[(ss2, FT_COLOUR)])
        timed_wait(win, FT_STIM_DUR)

        response, rt_val = collect_ft_response(win)
        chosen_cond = trial['first_cond'] if response == '1' else trial['second_cond']
        core.wait(0.5)

        draw_ft_blank(win)
        timed_wait(win, FT_ISI_DUR)

        results.append({
            'trial_num'   : t_idx + 1,
            'true_pair'   : trial['true_pair'],
            'reversed'    : int(trial['reversed']),
            'first_cond'  : trial['first_cond'],
            'second_cond' : trial['second_cond'],
            'first_stims' : f"stim{fs1}|stim{fs2}",
            'second_stims': f"stim{ss1}|stim{ss2}",
            'response'    : response,
            'chosen_cond' : chosen_cond,
            'rt'          : round(rt_val, 4),
        })

    return results

# --------------- Familiarity Test — console verification ---------------

def print_ft_verification(label, trials):
    print(f'\n  -- FT [{label}] verification --')
    cnt = Counter()
    for t in trials:
        for s in t['true_stims'] + t['foil_stims']:
            cnt[s] += 1
    ok_count = all(v == 4 for v in cnt.values())
    print(f'    stim appearance counts (target 4 each): {dict(cnt)}  '
          f'{"OK" if ok_count else "FAIL"}')

    adj_ok = all(trials[i]['true_pair'] != trials[i + 1]['true_pair']
                 for i in range(len(trials) - 1))
    print(f'    no adjacent same true_pair: {"OK" if adj_ok else "FAIL"}')

    first_cnt = Counter(t['first_cond'] for t in trials)
    balance_ok = first_cnt.get('true', 0) == 3 and first_cnt.get('foil', 0) == 3
    print(f'    true-first/foil-first (target 3/3): {dict(first_cnt)}  '
          f'{"OK" if balance_ok else "FAIL"}')

# --------------- Awareness Questionnaire ---------------

def ask_yn(win, question):
    stim = visual.TextStim(win, text=question + '\n\n(Y / N)',
                           height=1.0, font='NanumSquare', color='black',
                           units='deg', wrapWidth=35)
    stim.draw()
    win.flip()
    keys = event.waitKeys(keyList=['y', 'n', QUIT_KEY])
    if QUIT_KEY in keys:
        win.close()
        core.quit()
    return keys[0]


def collect_text(win, kb, prompt):
    prompt_stim = visual.TextStim(win, text=prompt,
                                  height=0.9, color='black',
                                  font='NanumSquare', units='deg',
                                  pos=(0, 5), wrapWidth=35, alignText='left')
    textbox = visual.TextBox2(win, text='', pos=(0, -3), units='deg',
                              size=(35, 8), color='black', fillColor='white',
                              borderColor='black', editable=True,
                              font='Malgun Gothic', letterHeight=0.9,
                              alignment='top left')
    while True:
        prompt_stim.draw()
        textbox.draw()
        win.flip()
        keys = kb.getKeys(keyList=['return', QUIT_KEY])
        for k in keys:
            if k.name == 'return':
                if textbox.text.strip():
                    return textbox.text.strip()
            if k.name == QUIT_KEY:
                win.close()
                core.quit()


def run_awareness(win, kb, sub_code, timestamp):
    q1 = ask_yn(win, '과제를 진행하면서 특정한 규칙이 있다고 느꼈나요?')
    q2 = ''
    if q1 == 'y':
        q2 = collect_text(win, kb,
                          '어떤 규칙을 느꼈는지 적어주세요.\n\n'
                          '모두 적은 뒤 엔터를 누르시면 다음 화면으로 넘어갑니다.')
    aw_fname = f'stVSL_{sub_code}_A1_{timestamp}.csv'
    pd.DataFrame([{'q1': q1, 'q2': q2}]).to_csv(
        aw_fname, index=False, encoding='utf-8-sig')
    print(f'[Awareness] Saved: {aw_fname}')
    event.clearEvents()

# --------------- Main ---------------

if __name__ == '__main__':
    random.seed()

    # 1. Participant info
    subjInfo  = get_subj_info()
    sub_code  = subjInfo[0].strip()
    sub_age   = subjInfo[1].strip()
    sub_sex   = subjInfo[2]
    timestamp = datetime.now().strftime('%Y%m%d_%H%M%S')

    # 2. Window
    win = setup_display()

    # 3. Stimuli and colours
    pairs_dict = assign_stimuli()
    orient_to_pair, pair_to_orient = assign_pair_orientation(pairs_dict)

    contour = build_contour()
    (hue_base, palette_hues, palette_rgb,
     palette_hex, palette_labs, de_adj) = make_palette(contour)

    stim_imgs  = build_stim_images(win, pairs_dict, palette_rgb)
    grid_lines = create_grid_lines(win)

    # 4. Participant assignment: diagonal dir + FT task type + subtask order
    assignment = get_participant_assignment(sub_code)
    d1_dir        = assignment['d1_dir']
    id_num        = assignment['num']
    task_type     = assignment['task_type']
    subtask_order = assignment['subtask_order']
    configs_18 = enumerate_display_configs(d1_dir)
    print(f'[Config] d1_dir={d1_dir}  task={task_type}  '
          f'subtask_order={subtask_order}  |  configs: {len(configs_18)}')
    print(f'[Colour] base hue {hue_base:.1f} deg  |  ' + '  '.join(palette_hex))

    # 5. Generate 144 trials
    all_trials, colour_plan = generate_144_trials(configs_18, pairs_dict, orient_to_pair)

    # 6. Save stimulus assignment CSV (merged with participant-level assignment info)
    subtask_order_out = subtask_order if task_type == 'A' else ''
    assign_rows = []
    for pid, info in pairs_dict.items():
        row = {
            'sub_code'     : sub_code,
            'id_num'       : id_num,
            'age'          : sub_age,
            'sex'          : sub_sex,
            'd1_dir'       : d1_dir,
            'task_type'    : task_type,
            'subtask_order': subtask_order_out,
            'set'          : pid,
            'orient'       : pair_to_orient[pid],
            'ST'           : f"stim{info['ST']}",
            'S'            : f"stim{info['S']}",
            'T'            : f"stim{info['T']}",
            'hue_base'     : round(hue_base, 3),
            'de_adjacent'  : round(de_adj, 3),
            'de_to_bg'     : COLOUR_DE_TO_BG,
        }
        for i, (hx, lab) in enumerate(zip(palette_hex, palette_labs)):
            L, a, b = lab
            row[f'colour{i}_hex']   = hx
            row[f'colour{i}_Lstar'] = round(L, 2)
            row[f'colour{i}_Cstar'] = round(math.hypot(a, b), 2)
            row[f'colour{i}_hue']   = round(math.degrees(math.atan2(b, a)) % 360, 2)
        assign_rows.append(row)
    assign_df    = pd.DataFrame(assign_rows)
    assign_fname = f'stVSL_{sub_code}_Assignment_{timestamp}.csv'
    assign_df.to_csv(assign_fname, index=False)

    # 7. Console output
    print_stimulus_assignment(pairs_dict, orient_to_pair, d1_dir, id_num,
                              hue_base, palette_hex, palette_labs, de_adj)
    print_trial_sequence(all_trials)
    print_design_verification(all_trials, pairs_dict, colour_plan)
    sys.stdout.flush()

    # 8. Instruction
    show_instruction(win,
        '지금부터 화면에 나타나는 도형들을 주의 깊게 살펴보세요.\n\n'
        '특별한 과제는 없습니다.\n\n'
        '준비되면 스페이스바를 눌러주세요.')

    # 9. Familiarization phase (144 trials)
    results, attn_results = run_familiarization(
        win, all_trials, stim_imgs, grid_lines, palette_rgb, sub_code, timestamp
    )

    # 10. Save FP data
    main_fname = f'stVSL_{sub_code}_FP_{timestamp}.csv'
    pd.DataFrame(results).to_csv(main_fname, index=False)
    print(f'\n[Main] FP data saved: {main_fname}')

    attn_fname = f'stVSL_{sub_code}_AC_{timestamp}.csv'
    pd.DataFrame(attn_results).to_csv(attn_fname, index=False)
    print(f'[Attn] Data saved: {attn_fname}')

    # 11. Awareness (immediately after familiarization)
    kb = keyboard.Keyboard()
    run_awareness(win, kb, sub_code, timestamp)

    # 12. Build FT trial set(s) for this participant's assigned task
    fixation = create_fixation(win)

    if task_type == 'A':
        spatial_trials  = order_ft_trials(build_ft_trials(pairs_dict, 'ST', 'S'))
        temporal_trials = order_ft_trials(build_ft_trials(pairs_dict, 'ST', 'T'))
        print_ft_verification('spatial',  spatial_trials)
        print_ft_verification('temporal', temporal_trials)
    else:
        indirect_trials = order_ft_trials(build_ft_trials(pairs_dict, 'S', 'T'))
        print_ft_verification('indirect', indirect_trials)
    sys.stdout.flush()

    # 13. Break before FT
    show_break(win, duration_s=180)

    # 14. Run FT subtask(s)
    SPATIAL_STYLE_INSTRUCTION = (
        '지금부터 두 개의 도형이 나란히 짝을 이루어 두 번 제시됩니다.\n\n'
        '앞의 두 개가 첫 번째 쌍, 십자가(+) 표시 이후 나오는 두 개가 두 번째 쌍입니다.\n\n\n'
        '첫 번째 쌍이 더 익숙하다고 느껴지면 1을,\n\n'
        '두 번째 쌍이 더 익숙하다고 느껴지면 2를 눌러주세요.\n\n\n'
        '준비되면 스페이스바를 눌러주세요.'
    )
    TEMPORAL_STYLE_INSTRUCTION = (
        '지금부터 도형이 하나씩, 총 네 개가 순서대로 제시됩니다.\n\n'
        '앞의 두 개가 첫 번째 쌍, 십자가(+) 표시 이후 나오는 두 개가 두 번째 쌍입니다.\n\n\n'
        '첫 번째 쌍이 더 익숙하다고 느껴지면 1을,\n\n'
        '두 번째 쌍이 더 익숙하다고 느껴지면 2를 눌러주세요.\n\n\n'
        '준비되면 스페이스바를 눌러주세요.'
    )

    if task_type == 'A':
        subtasks = (['spatial', 'temporal'] if subtask_order == 'spatial_first'
                    else ['temporal', 'spatial'])
        for sub_i, sub_name in enumerate(subtasks):
            if sub_name == 'spatial':
                show_instruction(win, SPATIAL_STYLE_INSTRUCTION)
                ft_results = run_spatial_ft(
                    win, spatial_trials, stim_imgs, pair_to_orient, d1_dir, fixation
                )
            else:
                show_instruction(win, TEMPORAL_STYLE_INSTRUCTION)
                ft_results = run_sequential_ft(win, temporal_trials, stim_imgs, fixation)

            ft_fname = f'stVSL_{sub_code}_FT_{sub_name}_{timestamp}.csv'
            pd.DataFrame(ft_results).to_csv(ft_fname, index=False)
            print(f'[FT] {sub_name} data saved: {ft_fname}')
    else:
        show_instruction(win, TEMPORAL_STYLE_INSTRUCTION)
        ft_results = run_sequential_ft(win, indirect_trials, stim_imgs, fixation)
        ft_fname = f'stVSL_{sub_code}_FT_indirect_{timestamp}.csv'
        pd.DataFrame(ft_results).to_csv(ft_fname, index=False)
        print(f'[FT] indirect data saved: {ft_fname}')

    # 15. End screen
    visual.TextStim(win, font='NanumSquare',
                    text='수고하셨습니다.\n\n연구자를 호출해주세요.',
                    height=1.2, color='black', wrapWidth=30).draw()
    win.flip()
    event.waitKeys(keyList=[QUIT_KEY])

    win.close()
    core.quit()
