from psychopy import visual, core, event, gui, misc
import psychopy.tools.filetools
from pathlib import Path
from psychopy.hardware import keyboard
from PIL import Image
import random
import numpy as np
import guandsave
from glob import glob
import pandas as pd
import guandsave_2
subjInfo = guandsave.getSubjInfo()
from psychopy.misc import fromFile
import csv

win = visual.Window([1200,800], color='white', monitor = "testMonitor", fullscr=True, units= 'deg')
filename = ['airplane','apple','axe','babycarriage','backpack','ball','balloon','basket','beanbagchair','bearteddy',
'bed','beermug','bell','bench','binoculars','bird','bongo','bonzai','boot','bottle','bowl','bowtie','breadloaf',
'broom','bucket','butterfly','button','cake','calculator','camcorder','camera','candleholderwithcandle',
'carfront','cat','ceilingfan','cellphone','chair','cherubstatue','christmastreeornamantball','clock',
'coatrack','coffeemug','coin','collar','compass','cookie','cookingpan','cookpot','decorativescreen',
'desk','dog','doll','dollhouse','donut','doorknob','dresser','dumbbell','earings','exercise_equipment',
'fan','fish hook','flashlight','frisbee','gamehandheld','garbagetrash','gift','glove','goggle','grill',
'guitar','hairbrush','hammer','handbag','handgun','hanger','hat','headband','headphone','helmet',
'hourglass','jacket','jack-o-lantern','juice','kayak','key','keychain','knife','lamp','lantern','lawnmower',
'leaves','lipstick','lock','makeupcompact','mask','meat','microscope','microwave','motorcycle','mp3player',
'muffins','mushroom','nailpolish','necklace','necktie','nunchaku','orifan','pants','patioloungechair',
'pen','phone','pipe','pitcher','pizza','razor','recordplayer','ring','ringbinder','rock','rollerskates',
'saltpeppershake','sandwich','scale','scissors','scrunchie','seashell','shoe','sippycup','snowglobe','socks',
'sodacan','sofa','speakers','spoon','stapler','stool','suit','suitcase','tablesmall','tape','telescope',
'tennisracquet','tent','tongs','toyhorse','toyrabbit','train','tree','tricycle','trophy','trumpet',
'turtle','umbrella','vase','videoGameController','watch','watergun','windchime','wineglass','yarn']


textureRes = 360


position_t = []
for i in range(40):
    position_t.append([-12.5,0])
for o in range(40):
    position_t.append([-4.5,0])
for t in range(40):
    position_t.append([4.5,0])
for e in range(40):
    position_t.append([12.5,0])
random.shuffle(position_t)


def MakingTrial_E():  # encoding
    target = [0]*12        #target1 trial
    starget1 = [1]*3        #target1 trial
    starget2 = [2]*3
    starget3 = [3]*3
    starget4 = [4]*3
    distractor1 = [5]*6 
    distractor2 = [6]*6 
    distractor3 = [7]*6 
    distractor4 = [8]*6 
    absent_t = [9]*24        #absent trial
    Trials = target + starget1 + starget2+ starget3 + starget4 + distractor1 + distractor2 + distractor3 + distractor4 + absent_t
    random.shuffle(Trials)
    return Trials

def MakingTrial_T():  # Test
    target = [0]*24        #target1 trial
    starget1 = [1]*6        #target1 trial
    starget2 = [2]*6
    starget3 = [3]*6
    starget4 = [4]*6
    distractor1 = [5]*12 
    distractor2 = [6]*12
    distractor3 = [7]*12
    distractor4 = [8]*12
    absent_t = [9]*48        #absent trial
    Trials = target + starget1 + starget2+ starget3 + starget4 + distractor1 + distractor2 + distractor3 + distractor4 + absent_t
    random.shuffle(Trials)
    return Trials

RT = core.Clock() # for reaction time #
kb = keyboard.Keyboard()
responseList = []
Blocks = list(range(1,4))

random.shuffle(filename)
Target_image = filename[0:24]
STarget1_image = filename[24:30]
STarget2_image = filename[30:36]
STarget3_image = filename[36:42]
STarget4_image = filename[42:48]
Distractor1_image = filename[48:60]
Distractor2_image = filename[60:72]
Distractor3_image = filename[72:84]
Distractor4_image = filename[84:96]
Absent_image = filename[96:144]


Shape = list(range(0,360))
Color = list(range(0,360))
n = list(range(0,360))

#random.shuffle로 모양과 색을 하나 선택한 뒤 거기서 degree에 맞게 +90도씩 사등분해서 할
si1= random.choice(Shape)
Slist = [((si1+120)%360),((si1+240)%360)]
random.shuffle(Slist)
si2 = Slist[0]
si3 = Slist[1]

ci1 = random.choice(Color)
Clist = [((ci1+120)%360), ((ci1+240)%360)]
random.shuffle(Clist)
ci2 = Clist[0]
ci3 = Clist[1]


# Stimuli
target = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci1}/VCS_{si1}_C{ci1}.jpg')
target_stim = visual.ImageStim(win, size = 2.2, image = target)
starget1 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci1}/VCS_{si2}_C{ci1}.jpg')       #color 공유 shape2
starget1_stim = visual.ImageStim(win, size = 2.2, image = starget1)
starget2 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci1}/VCS_{si3}_C{ci1}.jpg')       #color 공유 shape3
starget2_stim = visual.ImageStim(win, size = 2.2, image = starget2)
starget3 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci2}/VCS_{si1}_C{ci2}.jpg')       #shape 공유 color2
starget3_stim = visual.ImageStim(win, size = 2.2, image = starget3)
starget4 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci3}/VCS_{si1}_C{ci3}.jpg')       #shape 공유 color3
starget4_stim = visual.ImageStim(win, size = 2.2, image = starget4)
distractor1 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci2}/VCS_{si2}_C{ci2}.jpg')       
distractor1_stim = visual.ImageStim(win, size = 2.2, image = distractor1)
distractor2 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci2}/VCS_{si3}_C{ci2}.jpg')       
distractor2_stim = visual.ImageStim(win, size = 2.2, image = distractor2)
distractor3 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci3}/VCS_{si2}_C{ci3}.jpg')       
distractor3_stim = visual.ImageStim(win, size = 2.2, image = distractor3)
distractor4 = Path(f'C:/Users/309-2/Desktop/YG/Stimuli/C{ci3}/VCS_{si3}_C{ci3}.jpg')       
distractor4_stim = visual.ImageStim(win, size = 2.2, image = distractor4)


#image_stim = visual.ImageStim(win, size = 11.5, image = Stim)

n = [0,1,2,3]

target_image = []
starget1_image = []
starget2_image = []
starget3_image = []
starget4_image = []
distractor1_image = []
distractor2_image = []
distractor3_image = []
distractor4_image = []
absent_image = []

for i in Target_image:
    random.shuffle(n)
    target_image.append([i,n[0]])

for i in STarget1_image:
    random.shuffle(n)
    starget1_image.append([i,n[0]])
for i in STarget2_image:
    random.shuffle(n)
    starget2_image.append([i,n[0]])
for i in STarget3_image:
    random.shuffle(n)
    starget3_image.append([i,n[0]])
for i in STarget4_image:
    random.shuffle(n)
    starget4_image.append([i,n[0]])
    
for i in Distractor1_image:
    random.shuffle(n)
    distractor1_image.append([i,n[0]])
for i in Distractor2_image:
    random.shuffle(n)
    distractor2_image.append([i,n[0]])
for i in Distractor3_image:
    random.shuffle(n)
    distractor3_image.append([i,n[0]])
for i in Distractor4_image:
    random.shuffle(n)
    distractor4_image.append([i,n[0]])

for s in Absent_image:
    random.shuffle(n)
    absent_image.append([s,n[0]])

Jisimoon = visual.ImageStim(win)
Jisi = ['jisi1.png','jisi2.png','jisi3.png','jisi4.png','jisi5.png','jisi6.png']
stim = visual.ImageStim(win,size = 11.5)

#Start Experiment
Jisimoon.image = Jisi[0]
Jisimoon.draw()
target_stim.pos = [0.0, -6.0]
target_stim.draw()
win.flip()
keys = event.waitKeys(keyList = ['space'])

encoding = []
test = []                      
practice = []
ox = 0
practice_list = []
p = [0,0,0,1,1,1,2,2,2,3,3,3,4,4,4,5,5,5,6,6,6,7,7,7,8,8,8]
p = p*2
random.shuffle(p)
target_stim.pos = [0.0, 0.0]
target_stim.size = 1.8
for p_num in p:
    if p_num == 0:
        target_stim.pos = [0.0, 0.0]
        target_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 0
            keyp = [['x',0]]
        else:
            ox = 1
    elif p_num == 1:
        starget1_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 0
            keyp = [['x',0]]
        else:
            ox = 1
    elif p_num == 2:
        starget2_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 0
            keyp = [['x',0]]
        else:
            ox = 1
    elif p_num == 3:
        starget3_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 0
            keyp = [['x',0]]
        else:
            ox = 1
    elif p_num == 4:
        starget4_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 0
            keyp = [['x',0]]
        else:
            ox = 1
    elif p_num == 5:
        distractor1_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 1
            keyp = [['o',0]]
        else:
            ox = 0
    elif p_num == 6:
        distractor2_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 1
            keyp = [['o',0]]
        else:
            ox = 0
    elif p_num == 7:
        distractor3_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 1
            keyp = [['o',0]]
        else:
            ox = 0
    elif p_num == 8:
        distractor4_stim.draw()
        win.flip()
        RT.reset()
        keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
        core.wait(0.2)
        win.flip()
        core.wait(0.8)
        if keyp == None:
            ox = 1
            keyp = [['o',0]]
        else:
            ox = 0
    if ox == 0:
        Jisimoon.image = Jisi[3]
        target_stim.pos = [0.0, -6.0]
        Jisimoon.draw()
        target_stim.draw()
        win.flip()
        core.wait(1)

    practice.append([subjInfo[0],p_num, keyp, ox])      # color, 반응, 정답 

Jisimoon.image = Jisi[1]
Jisimoon.draw()
target_stim.pos = [0.0, -6.0]
target_stim.draw()
win.flip()
keys = event.waitKeys(keyList = ['space'])
# 블록 간 새 시행 만들고 무선화하기

target_image_list = target_image
starget1_image_list = starget1_image
starget2_image_list = starget2_image
starget3_image_list = starget3_image
starget4_image_list = starget4_image
distractor1_image_list = distractor1_image
distractor2_image_list = distractor2_image
distractor3_image_list = distractor3_image
distractor4_image_list = distractor4_image
absent_image_list = absent_image

target_stim.size = 1.8

for Block in Blocks:
    if Block < 3:
        trials = MakingTrial_E()
        t1 = 0
        t2 = 0
        t3 = 0
        t4 = 0
        t5 = 0
        t6 = 0
        t7 = 0
        t8 = 0
        t9 = 0
        t10 = 0
        random.shuffle(target_image_list)
        random.shuffle(starget1_image_list)
        random.shuffle(starget2_image_list)
        random.shuffle(starget3_image_list)
        random.shuffle(starget4_image_list)
        random.shuffle(distractor1_image_list)
        random.shuffle(distractor2_image_list)
        random.shuffle(distractor3_image_list)
        random.shuffle(distractor4_image_list)
        random.shuffle(absent_image_list)
        for trial in trials:
            if trial == 0:
                a1 = target_image_list[t1]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                image_stim = visual.ImageStim(win, size = 11.5, image = k)
                image_stim.draw()
                target_stim.pos = [7.0,0.0]
                target_stim.draw()
                target_stim.pos = [-7.0,0.0]
                target_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 0
                    keyp = [['x',0]]
                else:
                    ox = 1
                t1= t1+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci1}/VCS_{si1}_C{ci1}',a1,keyp,ox,keyp[0][1]])
            elif trial == 1:
                a2 = starget1_image_list[t2]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                image_stim = visual.ImageStim(win, size = 11.5, image = k)
                image_stim.draw()
                starget1_stim.pos = [7.0,0.0]
                starget1_stim.draw()
                starget1_stim.pos = [-7.0,0.0]
                starget1_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 0
                    keyp = [['x',0]]
                else:
                    ox = 1
                t2= t2+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci1}/VCS_{si2}_C{ci1}',a2,keyp,ox,keyp[0][1]])
            elif trial == 2:
                a3 = starget2_image_list[t3]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                starget2_stim.pos = [7.0,0.0]
                starget2_stim.draw()
                starget2_stim.pos = [-7.0,0.0]
                starget2_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 0
                    keyp = [['x',0]]
                else:
                    ox = 1
                t3 = t3+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci1}/VCS_{si3}_C{ci1}',a3,keyp,ox,keyp[0][1]])
            elif trial == 3:
                a4 = starget3_image_list[t4]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                starget3_stim.pos = [7.0,0.0]
                starget3_stim.draw()
                starget3_stim.pos = [-7.0,0.0]
                starget3_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 0
                    keyp = [['x',0]]
                else:
                    ox = 1
                t4 = t4+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci2}/VCS_{si1}_C{ci2}',a4,keyp,ox,keyp[0][1]])
            elif trial == 4:
                a5 = starget4_image_list[t5]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a5[0]}/{a5[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                starget4_stim.pos = [7.0,0.0]
                starget4_stim.draw()
                starget4_stim.pos = [-7.0,0.0]
                starget4_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 0
                    keyp = [['x',0]]
                else:
                    ox = 1
                t5 = t5+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci3}/VCS_{si1}_C{ci3}',a5,keyp,ox,keyp[0][1]])
            elif trial == 5:
                a6 = distractor1_image_list[t6]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a6[0]}/{a6[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                distractor1_stim.pos = [7.0,0.0]
                distractor1_stim.draw()
                distractor1_stim.pos = [-7.0,0.0]
                distractor1_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 1
                    keyp = [['o',0]]
                else:
                    ox = 0
                t6 = t6+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci2}/VCS_{si2}_C{ci2}',a6,keyp,ox,keyp[0][1]])
            elif trial == 6:
                a7 = distractor2_image_list[t7]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a7[0]}/{a7[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                distractor2_stim.pos = [7.0,0.0]
                distractor2_stim.draw()
                distractor2_stim.pos = [-7.0,0.0]
                distractor2_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 1
                    keyp = [['o',0]]
                else:
                    ox = 0
                t7 = t7+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci2}/VCS_{si3}_C{ci2}', a7,keyp,ox,keyp[0][1]])
            elif trial == 7:
                a8 = distractor3_image_list[t8]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a8[0]}/{a8[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                distractor3_stim.pos = [7.0,0.0]
                distractor3_stim.draw()
                distractor3_stim.pos = [-7.0,0.0]
                distractor3_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 1
                    keyp = [['o',0]]
                else:
                    ox = 0
                t8 = t8+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci3}/VCS_{si2}_C{ci3}', a8,keyp,ox,keyp[0][1]])
            elif trial == 8:
                a9 = distractor4_image_list[t9]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a9[0]}/{a9[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                distractor4_stim.pos = [7.0,0.0]
                distractor4_stim.draw()
                distractor4_stim.pos = [-7.0,0.0]
                distractor4_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 1
                    keyp = [['o',0]]
                else:
                    ox = 0
                t9 = t9+1
                encoding.append([subjInfo[0],Block,trial,f'C{ci3}/VCS_{si3}_C{ci3}',a9,keyp,ox,keyp[0][1]])
            
            else:
                a10 = absent_image_list[t10]
                k = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a10[0]}/{a10[1]}.jpg')
                image_stim = visual.ImageStim(win,size = 11.5, image = k)
                image_stim.draw()
                win.flip()
                RT.reset()
                keyp = event.waitKeys(maxWait = 1, keyList = ['space'], timeStamped = RT)
                core.wait(0.5)
                win.flip()
                core.wait(0.5)
                if keyp == None:
                    ox = 1
                    keyp = [['o',0]]
                else:
                    ox = 0
                t10 = t10+1
                encoding.append([subjInfo[0],Block, trial,'',a10,keyp,ox,keyp[0][1]])
        
        if Block < 2:
            a = 0
            for i in list(range(72)):
                a = a+ encoding[i][6]
            p = (a/72)*100
            Jisimoon.image = Jisi[2]
            Jisimoon.draw()
            text_stim = visual.TextStim(win, text = f'반응 단계의 정확도는 {p}%였습니다.', font = 'Open Sans', height = 1.0, color = 'black', pos = [0.0, -3.0])
            target_stim.pos = [0.0, -6.0]
            target_stim.draw()
            win.flip()
            keys = event.waitKeys(keyList = ['space'])
            target_image_list = target_image_list[12:]
            starget1_image_list = starget1_image_list[3:]
            starget2_image_list = starget2_image_list[3:]
            starget3_image_list = starget3_image_list[3:]
            starget4_image_list = starget4_image_list[3:]
            distractor1_image_list = distractor1_image_list[6:]
            distractor2_image_list = distractor2_image_list[6:]
            distractor3_image_list = distractor3_image_list[6:]
            distractor4_image_list = distractor4_image_list[6:]
            absent_image_list = absent_image_list[24:]
        else:
            Jisimoon.image = Jisi[4]
            Jisimoon.draw()
            win.flip()
            keys = event.waitKeys(keyList = ['space'])
    else:
        trials = MakingTrial_T()
        target_image_list = target_image
        starget1_image_list = starget1_image
        starget2_image_list = starget2_image
        starget3_image_list = starget3_image
        starget4_image_list = starget4_image
        distractor1_image_list = distractor1_image
        distractor2_image_list = distractor2_image
        distractor3_image_list = distractor3_image
        distractor4_image_list = distractor4_image
        absent_image_list = absent_image
        t1 = 0
        t2 = 0
        t3 = 0
        t4 = 0
        t5 = 0
        t6 = 0
        t7 = 0
        t8 = 0
        t9 = 0
        t10 = 0
        random.shuffle(target_image_list)
        random.shuffle(starget1_image_list)
        random.shuffle(starget2_image_list)
        random.shuffle(starget3_image_list)
        random.shuffle(starget4_image_list)
        random.shuffle(distractor1_image_list)
        random.shuffle(distractor2_image_list)
        random.shuffle(distractor3_image_list)
        random.shuffle(distractor4_image_list)
        random.shuffle(absent_image_list)
        n1 = 0
        for trial in trials:
            A_list = [[-12.5,0],[-4.5,0],[4.5,0],[12.5,0]]
            k_list = ['d','f','j','k']
            p_list = [[-12.5,0],[-4.5,0],[4.5,0],[12.5,0]]
            p_list.remove(position_t[n1])
            random.shuffle(p_list)
            if trial == 0:
                b = [0,1,2,3]
                a1 =  target_image_list[t1]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t1 = t1+1
            elif trial == 1:
                b = [0,1,2,3]
                a1 =  starget1_image_list[t2]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t2 = t2+1
            elif trial == 2:
                b = [0,1,2,3]
                a1 =  starget2_image_list[t3]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t3 = t3+1
            elif trial == 3:
                b = [0,1,2,3]
                a1 =  starget3_image_list[t4]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t4 = t4+1
            elif trial == 4:
                b = [0,1,2,3]
                a1 =  starget4_image_list[t5]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t5 = t5+1
            elif trial == 5:
                b = [0,1,2,3]
                a1 =  distractor1_image_list[t6]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t6 = t6+1
            elif trial == 6:
                b = [0,1,2,3]
                a1 =  distractor2_image_list[t7]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t7 = t7+1
            elif trial == 7:
                b = [0,1,2,3]
                a1 =  distractor3_image_list[t8]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t8 = t8+1
            elif trial == 8:
                b = [0,1,2,3]
                a1 =  distractor4_image_list[t9]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t9 = t9+1
            elif trial == 9:
                b = [0,1,2,3]
                a1 =  absent_image_list[t10]
                b.remove(a1[1])
                random.shuffle(b)
                a2 = [a1[0],b[0]]
                a3 = [a1[0],b[1]]
                a4 = [a1[0],b[2]]
                k1 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a1[0]}/{a1[1]}.jpg')
                k2 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a2[0]}/{a2[1]}.jpg')
                k3 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a3[0]}/{a3[1]}.jpg')
                k4 = Path(f'C:/Users/309-2/Desktop/YG/17_objects/{a4[0]}/{a4[1]}.jpg')
                t17 = t10+1
            image_stim1 = visual.ImageStim(win,size = 7.0, image = k1,pos = position_t[n1])
            image_stim2 = visual.ImageStim(win,size = 7.0, image = k2,pos = p_list[0])
            image_stim3 = visual.ImageStim(win,size = 7.0, image = k3,pos = p_list[1])
            image_stim4 = visual.ImageStim(win,size = 7.0, image = k4,pos = p_list[2])
            text_stim1 = visual.TextStim(win, text = 'd', font = 'Open Sans', height = 1.0, color = 'black',pos = [-12.5,-5.8])
            text_stim2 = visual.TextStim(win, text = 'f', font = 'Open Sans', height = 1.0, color = 'black',pos = [-4.5,-5.8])
            text_stim3 = visual.TextStim(win, text = 'j', font = 'Open Sans',height = 1.0, color = 'black',pos = [4.5,-5.8])
            text_stim4 = visual.TextStim(win, text = 'k', font = 'Open Sans',height = 1.0, color = 'black',pos = [12.5,-5.8])
            image_stim1.draw()
            image_stim2.draw()
            image_stim3.draw()
            image_stim4.draw()
            text_stim1.draw()
            text_stim2.draw()
            text_stim3.draw()
            text_stim4.draw()
            win.flip()
            RT.reset()
            keyp = event.waitKeys(keyList = ['d','f','j','k'], timeStamped = RT)
            if A_list.index(position_t[n1]) == k_list.index(keyp[0][0]):
                ox = 1
            else:
                ox = 0
            test.append([subjInfo[0],Block, trial,a1,a2,a3,a4,keyp[0][0],ox,keyp[0][1]])
            n1 = n1+1

Jisimoon.image = Jisi[5]
Jisimoon.pos = [0.0, 0.0]
Jisimoon.draw()
win.flip()
keys = event.waitKeys(keyList = ['space'])
win.close()


def save_to_csv(total, filename, headers=None):
    with open(filename, mode='w', newline='') as csvfile:
        writer = csv.writer(csvfile)
        # headers가 지정되면 첫 번째 행에 변수명 헤더를 작성
        if headers:
            writer.writerow(headers)
        # total 리스트의 각 항목을 CSV 파일에 쓰기
        writer.writerows(total)
        
headers_prac = ['ID','cond', 'keyp', 'ox']         
headers_encoding = ['ID','Block','cond','Stim','image','keyp','ox','RT']
headers_test = ['ID','Block', 'cond','a1','a2','a3','a4','response_key','ox','RT']
save_to_csv(encoding,f'Ex_{subjInfo[0]}_{subjInfo[1]}_{subjInfo[2]}.csv',headers_encoding)
save_to_csv(practice,f'Pr_{subjInfo[0]}_{subjInfo[1]}_{subjInfo[2]}.csv',headers_prac)
save_to_csv(test,f'Test_{subjInfo[0]}_{subjInfo[1]}_{subjInfo[2]}.csv',headers_test)





