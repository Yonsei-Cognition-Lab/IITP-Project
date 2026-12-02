# exp1_1_groupA.py  —  실험 1-1 A
import os, csv, glob, random
from datetime import datetime
import numpy as np
from PIL import Image
from psychopy import visual, core, event, gui, monitors
from psychopy.tools.monitorunittools import deg2pix

#
HIGH_DIR = "D:/SE/final_set/high"
LOW_DIR  = "D:/SE/final_set/low" 
PRAC_HIGH_DIR = "D:/SE/stimuli/prac_high"
PRAC_LOW_DIR  = "D:/SE/stimuli/prac_low_flipped"
MASK_DIR = "stimuli/mask/"
FONT = "Malgun Gothic"
FONT_FILES = [ 
    r"C:\Windows\Fonts\malgun.ttf", r"C:\Windows\Fonts\malgunbd.ttf",
    "/System/Library/Fonts/AppleSDGothicNeo.ttc",
    "/usr/share/fonts/truetype/nanum/NanumGothic.ttf"]
TXT_H, TXT_WRAP = 0.8, 30        
MON_NAME, MON_WIDTH_CM, MON_DIST_CM = "expMon", 53.0, 57.0   
SCREEN_PX = [1920, 1080]
BG_RGB = (128, 128, 128) 
FULLSCR = True
CHECK_SIZE = False
REFRESH_HZ = 120
OBJ_SIZE_DEG = 4.8
STIM_DUR, ISI, MASK, RETENTION, ITI_BLANK, ITI_FIX = 0.2, 0.2, 0.2, 1.0, 1.0, 1.0 
N_PER_CELL, N_BLOCKS, TPB, N_PRAC = 24, 8, 36, 4
MAX_RUN = 2
RUN_MEANINGS = ('high',) 
NEED = 648

# Fixations
FIX_PX,  FIX_THICK_PX  = 11, 2
FIXL_PX, FIXL_THICK_PX = 41, 5

PERMS = {
    'same': ([[0,1,2,3]],                     [0]),
    'high': ([[1,2,3,0],[3,0,1,2],[2,3,0,1]], [6,6,8]),
    'low':  ([[1,3,0,2],[2,0,3,1],[3,2,1,0]], [6,6,8]),
}

#Participants
def getSubjInfo():
    dlg = gui.Dlg(title=u'실험 1-1 A')
    dlg.addText('참가자 정보', color='Blue')
    dlg.addField('참가자번호:', tip='숫자')
    dlg.addField('나이:')
    dlg.addField('성별:', choices=['female','male'])
    info = dlg.show()
    if not dlg.OK:
        print('취소됨'); core.quit()
    if isinstance(info, dict): info = list(info.values())
    return info

info = getSubjInfo()
try:
    PNUM = int(info[0])
except (ValueError, TypeError):
    print('참가자번호는 숫자여야 합니다'); core.quit()
AGE, SEX = info[1], info[2]
CB = PNUM % 4 
SAME_KEY, DIFF_KEY = ('a','l') if CB in (0, 1) else ('l','a')

# Stimuli
def index_folder(d):
    exts = ('.png','.jpg','.jpeg','.bmp')
    return {os.path.splitext(os.path.basename(f))[0]: f
            for f in glob.glob(os.path.join(d, "*")) if f.lower().endswith(exts)}
PATH = {'high': index_folder(HIGH_DIR), 'low': index_folder(LOW_DIR)}
ids = sorted(set(PATH['high']) & set(PATH['low']))
assert ids, "high/low 폴더에 파일명이 같은 이미지가 없습니다"

PRAC_PATH = {'high': index_folder(PRAC_HIGH_DIR), 'low': index_folder(PRAC_LOW_DIR)}
PRAC_POOL = {m: sorted(PRAC_PATH[m]) for m in ('high','low')}
for m in ('high','low'):
    assert len(PRAC_POOL[m]) >= 5, "연습 %s 폴더에 최소 5장이 필요합니다 (권장 9장)" % m

split = ids[:]; random.Random(999).shuffle(split); h = len(split)//2 
A, B = split[:h], split[h:] 
POOLS = {'high': A, 'low': B} if CB in (0, 2) else {'high': B, 'low': A}
for m in ('high','low'):
    if len(POOLS[m]) < NEED:
        print("알림: %s %d장 < 무반복 필요 %d장 → 균등 반복 진행" % (m, len(POOLS[m]), NEED))

class Sampler:
    def __init__(self, pool, rng): self.pool, self.rng, self.deck = pool, rng, []
    def draw(self, k, exclude=()):
        out, held = [], []
        while len(out) < k:
            if not self.deck: self.deck = self.pool[:]; self.rng.shuffle(self.deck)
            x = self.deck.pop()
            (held if (x in exclude or x in out) else out).append(x)
        self.deck = held + self.deck
        return out

# Masks
MASK_FILES = sorted(glob.glob(os.path.join(MASK_DIR, "mask_*.png")))
assert MASK_FILES, ("%s 에 mask_*.png 가 없습니다. 실험 전에 make_masks.py 를 먼저 실행하세요." % MASK_DIR)

# Trials
def _cells(rng): 
    cells = {}
    for meaning in ('high','low'):
        for order in ('same','high','low'):
            perms, absv = PERMS[order]; base, rem = divmod(N_PER_CELL, len(perms))
            for change in (0, 1):
                lst = []
                for i,(perm,a) in enumerate(zip(perms, absv)):
                    k = base + (1 if i < rem else 0)
                    pos = ([0,1,2,3]*((k+3)//4))[:k]
                    rng.shuffle(pos)
                    for j in range(k):
                        lst.append(dict(meaning=meaning, order=order, change=change,
                                        test_perm=perm[:], abs_change=a,
                                        change_pos=pos[j] if change else None))
                rng.shuffle(lst)
                cells[(meaning, order, change)] = lst
    return cells

def _fix_runs(seq, rng, tries=50000):
    n = len(seq)
    def bad(i):
        m = seq[i]['meaning']
        if m not in RUN_MEANINGS or i < MAX_RUN: return False
        return all(seq[i-k]['meaning'] == m for k in range(1, MAX_RUN+1))
    def local_bad(idx):
        return sum(bad(k) for k in range(max(0, idx-MAX_RUN), min(n, idx+MAX_RUN+1)))
    for _ in range(tries):
        viol = [i for i in range(n) if bad(i)]
        if not viol: return seq
        i = rng.choice(viol)
        b0 = (i//TPB)*TPB; j = rng.randrange(b0, min(n, b0+TPB))
        if seq[j]['meaning'] == seq[i]['meaning']: continue
        before = local_bad(i) + local_bad(j)
        seq[i], seq[j] = seq[j], seq[i]
        if local_bad(i) + local_bad(j) >= before:
            seq[i], seq[j] = seq[j], seq[i]
    raise RuntimeError("연속 제약을 만족하는 순서를 만들지 못했습니다")

def build_trials(rng):
    cells = _cells(rng)
    per = N_PER_CELL // N_BLOCKS
    blocks = [[] for _ in range(N_BLOCKS)]
    for lst in cells.values():
        for b in range(N_BLOCKS): blocks[b].extend(lst[b*per:(b+1)*per])
    for bl in blocks: rng.shuffle(bl)
    trials = [t for bl in blocks for t in bl]
    trials = _fix_runs(trials, rng)
    for i,t in enumerate(trials):
        t['block']=i//TPB+1; t['trial_in_block']=i%TPB+1; t['trial_global']=i+1
    return trials

def build_practice(rng): 
    pt = []
    for meaning in ('high','low'):
        for change in (0, 1):
            order = rng.choice(('same','high','low'))
            perms, absv = PERMS[order]; i = rng.randrange(len(perms))
            pt.append(dict(meaning=meaning, order=order, change=change,
                           test_perm=perms[i][:], abs_change=absv[i],
                           change_pos=rng.randrange(4) if change else None))
    rng.shuffle(pt)
    for i,t in enumerate(pt):
        t['block']=0; t['trial_in_block']=i+1; t['trial_global']=i+1
    return pt

# Display
mon = monitors.Monitor(MON_NAME, width=MON_WIDTH_CM, distance=MON_DIST_CM)
mon.setSizePix(SCREEN_PX)
win = visual.Window(SCREEN_PX, monitor=mon, units='deg', color=BG_RGB,
                    colorSpace='rgb255', fullscr=FULLSCR)
win.mouseVisible = False 

def make_cross(size_px, thick_px):
    return [visual.Rect(win, units='pix', width=size_px, height=thick_px, fillColor='black', lineColor=None),
            visual.Rect(win, units='pix', width=thick_px, height=size_px, fillColor='black', lineColor=None)]
fix  = make_cross(FIX_PX,  FIX_THICK_PX)
fixL = make_cross(FIXL_PX, FIXL_THICK_PX)
img  = visual.ImageStim(win, size=OBJ_SIZE_DEG)
mask = visual.ImageStim(win, size=OBJ_SIZE_DEG, interpolate=False)
_ff = [f for f in FONT_FILES if os.path.exists(f)]
print("폰트 파일 %s" % (_ff if _ff else "없음 → 시스템 폰트 이름 '%s' 로만 시도" % FONT))
msg  = visual.TextStim(win, '', height=TXT_H, color='black', wrapWidth=TXT_WRAP,
                       font=FONT, fontFiles=_ff, alignText='center', anchorHoriz='center')
refresh = win.getActualFrameRate() or REFRESH_HZ
if abs(refresh - REFRESH_HZ) > 5:
    print("경고: 측정 주사율 %.1f Hz가 설정값 %d Hz와 다릅니다" % (refresh, REFRESH_HZ))
nf = lambda s: int(round(s*refresh))
def draw(stim):
    if stim is None: return
    for s in (stim if isinstance(stim, list) else [stim]): s.draw()
def hold(stim, fr):
    for _ in range(fr): draw(stim); win.flip()
def show_msg(text, auto=None):
    msg.text = text; msg.draw(); win.flip()
    event.waitKeys(maxWait=auto, keyList=['space']) if auto else event.waitKeys(keyList=['space'])

OBJ_PX = deg2pix(OBJ_SIZE_DEG, mon)
print("이미지 %.1f° = %.1f px  (모니터 %.1f cm / %d px = %.2f px/cm, 거리 %.1f cm → %.2f px/deg)"
      % (OBJ_SIZE_DEG, OBJ_PX, MON_WIDTH_CM, SCREEN_PX[0], SCREEN_PX[0]/MON_WIDTH_CM,
         MON_DIST_CM, OBJ_PX/OBJ_SIZE_DEG))
print("응시점 %d px = %.2f°, 반응응시점 %d px = %.2f°"
      % (FIX_PX, FIX_PX/(OBJ_PX/OBJ_SIZE_DEG), FIXL_PX, FIXL_PX/(OBJ_PX/OBJ_SIZE_DEG)))
_w, _h = Image.open(PATH['high'][ids[0]]).size
if _w != _h:
    print("경고: 원본 이미지가 정사각형이 아닙니다 (%d×%d). size=%.1f° 로 강제되면 종횡비가 왜곡됩니다." % (_w, _h, OBJ_SIZE_DEG))
if CHECK_SIZE:                 
    frame = visual.Rect(win, units='pix', width=OBJ_PX, height=OBJ_PX, lineColor='red', lineWidth=3, fillColor=None)
    img.image = PATH['high'][ids[0]]
    msg.text = "이미지 %.1f° = %.0f px\n빨간 테두리와 이미지 가장자리가 일치해야 합니다\n[스페이스]" % (OBJ_SIZE_DEG, OBJ_PX)
    msg.pos = (0, -5)
    img.draw(); frame.draw(); msg.draw(); win.flip(); event.waitKeys(keyList=['space'])
    msg.pos = (0, 0)

def quit_exp():
    win.close()
    core.quit()
event.globalKeys.clear()
event.globalKeys.add(key='q', func=quit_exp)

# Trial routine
def show_seq(sids, meaning): 
    for sid in sids:
        img.image = PATHS[meaning][sid]; hold(img, nf(STIM_DUR)); hold(None, nf(ISI))

def run_trial(t, feedback=False):
    mem = samplers[t['meaning']].draw(4)
    test = [mem[i] for i in t['test_perm']]
    foil = samplers[t['meaning']].draw(1, exclude=mem)[0] if t['change'] else None
    if t['change']: test[t['change_pos']] = foil
    t['correct_resp'] = 'different' if t['change'] else 'same'
    t['encode_pos'] = t['test_perm'][t['change_pos']] if t['change'] else None
    mask_file = rng.choice(MASK_FILES); mask.image = mask_file

    show_seq(mem, t['meaning'])
    hold(mask, nf(MASK))
    hold(fix, nf(RETENTION))
    show_seq(test, t['meaning'])
    hold(mask, nf(MASK))
    draw(fixL); win.flip(); clk = core.Clock()
    rk, rt = event.waitKeys(keyList=[SAME_KEY, DIFF_KEY], timeStamped=clk)[0]
    resp = 'same' if rk == SAME_KEY else 'different'
    ok = (resp == t['correct_resp'])
    if feedback:
        msg.text = "정답입니다" if ok else "오답입니다"
        hold(msg, nf(1.0))
    hold(None, nf(ITI_BLANK)); hold(fix, nf(ITI_FIX))

    t.update(participant=PNUM, age=AGE, sex=SEX, key_map="%s=same"%SAME_KEY, 
             test_perm="_".join(map(str, t['test_perm'])),
             mem1=mem[0], mem2=mem[1], mem3=mem[2], mem4=mem[3],
             test1=test[0], test2=test[1], test3=test[2], test4=test[3], foil_id=foil,
             mask_file=os.path.basename(mask_file),
             response=resp, response_key=rk, rt=rt, correct=int(ok),
             timestamp=datetime.now().strftime("%Y-%m-%d_%H:%M:%S.%f")[:-3]) 
    return t

# Run
rng = random.Random(PNUM)
trials = build_trials(rng)
practice = build_practice(random.Random(2024))
os.makedirs("data", exist_ok=True)
fname = os.path.join("data", "data_P%03d_%s.csv"
                     % (PNUM, datetime.now().strftime("%Y%m%d_%H%M%S")))
FIELDS = ['participant','age','sex','key_map','block','trial_in_block','trial_global',
          'meaning','order','change','abs_change',
          'test_perm','change_pos','encode_pos',
          'mem1','mem2','mem3','mem4','test1','test2','test3','test4','foil_id','mask_file',
          'correct_resp','response','response_key','correct','rt','timestamp']
rows = []
def save_rows(): 
    with open(fname, "w", newline="", encoding="utf-8-sig") as fp:
        w = csv.DictWriter(fp, fieldnames=FIELDS); w.writeheader(); w.writerows(rows)

TASK_MSG = (
    "물체가 하나씩 차례로 나타납니다.\n\n"
    "물체가 제시되는 순서는 무시하고,\n"
    "물체 중 하나라도 바뀌면 '%s', 그대로면 '%s' 를 누르세요.\n\n"
    "실험 내내 '가-나-다-라-마-바-사'를\n소리내어 반복하세요."
) % (DIFF_KEY, SAME_KEY)

show_msg(TASK_MSG + "\n\n[스페이스를 눌러서 다음으로 넘어가세요.]")

show_msg("먼저 연습 %d회를 진행합니다.\n\n"
         "연습 시행에서는 정답/오답 피드백이 제공됩니다.\n\n"
         "[스페이스]" % N_PRAC)
PATHS = PRAC_PATH 
samplers = {m: Sampler(PRAC_POOL[m], random.Random(2024)) for m in ('high','low')}
hold(fix, nf(1.0))
for t in practice:
    run_trial(t, feedback=True)
    rows.append({f: t.get(f) for f in FIELDS}); save_rows()

show_msg("연습이 끝났습니다.\n이제 본 실험을 시작합니다.", auto=5.0)
show_msg(TASK_MSG + "\n\n"
         "본 실험에서는 정답/오답 피드백이\n제공되지 않습니다.\n\n"
         "[스페이스를 눌러서 실험을 진행하세요.]")
PATHS = PATH 
samplers = {m: Sampler(POOLS[m], rng) for m in ('high','low')}
hold(fix, nf(1.0))

for t in trials:
    run_trial(t)
    rows.append({f: t.get(f) for f in FIELDS}); save_rows()

    if t['trial_in_block']==TPB and t['block'] < N_BLOCKS:
        bl = [r for r in rows if r['block']==t['block']]
        acc = 100*sum(r['correct'] for r in bl)/len(bl)
        show_msg("%d번째 블록 정답률: %.0f%%\n\n잠시 쉬었다가 [스페이스]" % (t['block'], acc))
        hold(fix, nf(1.0))

show_msg("실험이 끝났습니다. 감사합니다.\n\n[스페이스]")
win.close(); core.quit()
