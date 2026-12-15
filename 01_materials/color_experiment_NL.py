#!/usr/bin/env python
# -*- coding: utf-8 -*-

## Import libraries

import numpy as np
import pandas as pd
from psychopy import prefs
prefs.hardware['audioDevice'] = ['HD-Audio Generic: ALC294 Analog (hw:1,0)','Headphones(Realtek(R) Audio)'] # type: ignore
from psychopy import core
import psychopy.sound as sound
from psychopy.visual import Window
from psychopy.visual.circle import Circle
from psychopy.visual.textbox2 import TextBox2
from psychopy.visual.slider import Slider
from psychopy.visual.elementarray import ElementArrayStim
from scipy.stats import truncnorm
from psychopy.hardware.keyboard import Keyboard
from psychopy.event import Mouse
from os import remove
from os.path import isfile
from sys import exit


## Counterbalancing

cb = np.random.choice([0,1], 2, replace=False) # Counterbalance index
colors = np.array(["blue", "red"])[cb]
colors_NL = np.array(["blauw", "rood"])[cb]
colors_NL_attrib = np.array(["blauwe", "rode"])[cb]
color_keys = np.array(["w", "d"]) # not indexed by cb to ensure counterbalancing
key_dict = dict(zip(color_keys, colors))
color_polarity = np.array([-1, 1])[cb]

## Color Values

means = np.array([.026, .05]) # Difference from 0.5, so high red is 0.55,
    # high blue is 0.45. Low red is 0.526, low blue is 0.474.
stds = np.array([.033, .1]) # standard deviations of the color values
low_high = np.array(["low", "high"]) # corresponding labels



## Flags

intro = False
staircase = False
confidence_block = False
main = True
debrief = True

## Create window

win = Window(monitor="testMonitor", screen=1, fullscr=True, units="pix", 
             color=[0,0,0], colorSpace="rgb")

refresh_rate = 120 # Monitor refresh rate in Hz

## Initialize keyboard, dataframe and clocks

kb = Keyboard()
global_clock = core.Clock()
trial_clock = core.Clock()
slider = Slider(win, ticks=(-100,0,100), granularity=1,
                labels=("Zeker Onjuist", "Onzeker", "Zeker Juist"), 
                startValue=0, markerColor="White", size=(1, 0.03), labelHeight=0.04, units="height")

intro_slider = Slider(win, ticks=(-100,0,100), granularity=1,
                labels=("Zeker Onjuist", "Onzeker", "Zeker Juist"), 
                startValue=0, markerColor="White", size=(1, 0.03), labelHeight=0.04, units="height", pos=(0, -0.1))

mouse = Mouse(visible=False)

def waitClick():
    mouse.clickReset()
    trial_clock.reset()
    while True:
        buttons = mouse.getPressed()
        escape = kb.getKeys(keyList=['escape'])
        if buttons == None:
            continue
        elif buttons[0] == 1:
            break
        elif len(escape) > 0:
            win.close()
            quit()

## Stimuli

## * Text

font = 'Noto Sans'
letter_height = 0.03

# Instruction objects
instruction_top = TextBox2(win, 'Hieronder zie je enkele voorbeelden van '\
                           'stimuli die je zal zien:', pos=(0, 0.3), 
                           units='height', alignment='center',
                           letterHeight=letter_height, font=font)

instruction_midtop = TextBox2(win, 'Welkom bij dit experiment!',
                              pos=(0, 0.15), units='height' ,alignment='center',
                              letterHeight=letter_height, font=font)

instruction_midbottom = TextBox2(win, 'In dit experiment zal je gekleurde '\
                                 'figuren op je scherm te zien krijgen.',
                                 pos=(0, 0), units='height',
                                 alignment='center', letterHeight=letter_height,
                                 font=font)

instruction_bottom = TextBox2(win, f"De taak is om te bepalen of de gemiddelde"\
                              f" kleur van deze figuren meer {colors_NL[0]} of "\
                              f"{colors_NL[1]} is, op een schaal van volledig "\
                              f"{colors_NL[0]} tot volledig {colors_NL[1]}.",
                              pos=(0, -0.14), units='height',
                              alignment='center', letterHeight=letter_height,
                              font=font)

timeout_instruction = TextBox2(win, 'Je reactie was te laat.\n Probeer op tijd'\
                               ' te reageren.', pos=(0,0.07), units='height',
                               alignment='center', letterHeight=letter_height,
                               font=font)

biastext1 = {0.3:
             f"Tijdens dit blok zijn 70% van de stimuli gemiddeld " \
                f"{colors_NL[0]}.",
             0.5:
             f"Tijdens dit blok zijn 50% van de stimuli gemiddeld " \
                f"{colors_NL[0]}.",
             0.7:
             f"Tijdens dit blok zijn 70% van de stimuli gemiddeld " \
                f"{colors_NL[1]}."}

biastext2 = {0.3:
             f"Het is waarschijnlijker dat een individuele trial gemiddeld " \
                f"{colors_NL[0]} is.",
             0.5:
             f"Het is even waarschijnlijk dat een individuele trial gemiddeld" \
                f" {colors_NL[0]} is als dat het gemiddeld {colors_NL[1]} is.",
             0.7:
             f"Het is waarschijnlijker dat een individuele trial gemiddeld" \
                f"{colors_NL[1]} is."}

biastext3 = 'Probeer deze informatie te gebruiken om de juiste beslissingen ' \
    'te maken.'

continue_text_1 = 'Klik op de linkermuisknop om verder te gaan'
continue_text_2 = 'Klik op de linkermuisknop om te beginnen met de taak'
continue_text_3 = 'Klik op de linkermuisknop om te beginnen met het volgende '\
    'blok'

continue_text = TextBox2(win, continue_text_1, pos=(0,-0.3), units='height', 
                         alignment='center', letterHeight=letter_height, font=font)

continue_time = 3 # Minimum time per introduction slide in seconds.

left_box_text = f"Links is een verzameling die gemiddeld {colors_NL[0]} is:"

right_box_text = f"Rechts is een verzameling die gemiddeld {colors_NL[1]} is:"

left_box = TextBox2(win, left_box_text, pos=(-0.25, 0.2), units='height', 
                    alignment='center', letterHeight=letter_height * 0.75,
                    size=[0.4, None], font=font)

right_box = TextBox2(win, right_box_text, pos=(0.25, 0.2), units='height',
                     alignment='center', letterHeight=letter_height * 0.75,
                     size=[0.4, None], font=font)

# Key guides
left_guide = TextBox2(win, f"{colors_NL[0]} = {color_keys[0].upper()}",
                      color=colors[0], pos=(-0.5, -0.5), units = "norm", alignment="center", letterHeight=letter_height)

right_guide = TextBox2(win, f"{colors_NL[1]} = {color_keys[1].upper()}",
                       color=colors[1],
                       pos=(0.5,-0.5), units="norm", alignment="center", 
                       letterHeight=letter_height)

## * Colors
def sample_value(means, stds):
    """Will result in RecursionError when means are outside of or too 
close to 0 and 1, or when standard deviations are too high."""
    values = np.random.standard_normal((n_circles, len(means)))
    values = (values - values.mean(axis=0)) / values.std(axis = 0)
    values = means + values * stds
    cutoff = np.any((values > 1) | (values < 0), axis=0)
    if any(cutoff):
        values[:,cutoff] = sample_value(np.array(means)[cutoff], np.array(stds)[cutoff])
    return values

def sample(means, stds):
    values = sample_value(means, stds)
    return np.transpose(np.stack(
        [values, np.zeros((n_circles, len(means))), 1 - values]))

## * Shapes

fixation = Circle(win, radius = 0.3, units = "deg")

n_circles = 8
outline_radius = 2.8      # radius of the circle arrangement
circle_size = 2.8 * 0.5   # radius of the colored circles

# Create colored circle positions
angles = np.linspace(0, 2*np.pi, n_circles, endpoint=False)
xs = outline_radius * np.cos(angles)
ys = outline_radius * np.sin(angles)
positions = np.column_stack([xs, ys])

# Introduction stimuli
intro_outline_radius = 0.05      # radius of the circle arrangement
intro_circle_size = 0.05 * 0.5   # radius of the colored circles

# Create colored circle positions
intro_xs = intro_outline_radius * np.cos(angles)
intro_ys = intro_outline_radius * np.sin(angles)
intro_positions = np.column_stack([intro_xs, intro_ys])

# `stim` is the main stimulus object that will be called throughout the 
# experiment, consisting of 8 circles layed out in a circle. The colors will 
# change using stim.colors.
stim = ElementArrayStim(
    win,
    nElements=n_circles,
    elementTex='none',              # solid shapes
    elementMask='circle',           # circle shape
    sizes=circle_size,
    xys=positions,
    units="deg",
    colors=np.zeros(shape=[8,3]),   # different color per element
    colorSpace = "rgb1"             # colors ranging from 0 to 1
)

intro_stim_left = ElementArrayStim(
    win,
    nElements=n_circles,
    elementTex='none',
    elementMask='circle',
    sizes=intro_circle_size,
    xys=intro_positions + [-0.25, 0.05],
    units='height',
    colors=sample([0.5 + color_polarity[0] * 0.026], [0.033])[0],
    colorSpace='rgb1'
)

intro_stim_right = ElementArrayStim(
    win,
    nElements=n_circles,
    elementTex='none',
    elementMask='circle',
    sizes=intro_circle_size,
    xys=intro_positions + [0.25, 0.05],
    units='height',
    colors=sample([0.5 + color_polarity[1] * 0.026], [0.033])[0],
    colorSpace='rgb1'
)

## Trial functions

def trial(color_value: list, stimulus_time: float = .16, 
          timeout: float = 1.5):
    global color_keys

    # Start with fixation (autoDraw)
    win.flip()

    trial_clock.reset()
    kb.clock.reset()
    kb.clearEvents()

    while trial_clock.getTime() < timeout:
        if trial_clock.getTime() < stimulus_time:
            stim.colors = color_value
            stim.draw()
       
        win.flip()

        keys = kb.getKeys(keyList = ['w', 'd', 'escape'])

        if len(keys) > 0:
            if keys[-1].name == 'escape':
                win.close()
                core.quit()
            pressed_key = keys[-1].name
            response = key_dict[pressed_key]
            rt = keys[-1].rt
            return response, rt

    return "NA", "Inf"

## Auditory feedback

feedback_duration = 0.2
sample_rate = 48000
low_tone = sound.audioclip.AudioClip.sine(duration = feedback_duration / 2, freqHz=400)
high_tone = sound.audioclip.AudioClip.sine(duration = feedback_duration / 2, freqHz=800)
correct_tone = low_tone + high_tone
incorrect_tone = high_tone + low_tone

snd = sound.Sound(secs = feedback_duration, sampleRate = sample_rate, stereo = True)

def auditory_feedback(correct):
    if correct:
        snd.setSound(correct_tone)
        snd.play()
        core.wait(feedback_duration)
    else:
        snd.setSound(incorrect_tone)
        snd.play()
        core.wait(feedback_duration)

## Confidence rating

def confidence_rating(maxTime = np.inf):
    """Not the proper way to use the slider but it works"""
    mouse.setPos((0,0))
    mouse.getRel()
    slider.reset()
    newPos = 0
    slider.markerPos = newPos
    slider.autoDraw = True
    win.flip()
    trial_clock.reset()

    while trial_clock.getTime() < maxTime:
        newPos += mouse.getRel()[0] # type: ignore
        newPos = min(max(newPos, -100), 100)
        slider.markerPos = newPos
        escape = kb.getKeys(keyList = ['escape'])
        # type: ignore
        win.flip()

        if mouse.getPressed()[0]: # type: ignore
            response = slider.markerPos
            rt = trial_clock.getTime()

            slider.autoDraw = False
            slider.markerColor = 'white'
            win.flip()

            return response, rt
        
        elif len(escape) > 0:
            win.close()
            quit()

    return "NA", "Inf"

## Get experimenter input and create data file

def screen_input(question: str):
    typed_text = ''
    text_completed = False
    question_box = TextBox2(win, question, letterHeight=0.05,
                            units='norm', pos=(0, 0.25), font=font, 
                            alignment='center', size=(None, 0.06))
    finish_box = TextBox2(win, "Klik op ENTER om door te gaan.",
                          letterHeight=0.05,units='norm', pos=(0, -0.25), 
                          font=font, alignment='center', size=(None, 0.06))
    show_text = TextBox2(win, typed_text, color='blue', letterHeight=0.05,
                         units = 'norm', alignment='center', size=(None, 0.06))
    question_box.draw()
    finish_box.draw()
    show_text.draw()
    win.flip()
    while not text_completed:
        pressed=kb.waitKeys()
        if pressed[-1].name == 'escape':
            win.close()
            core.quit()
        elif pressed[-1].name == 'return':
            text_completed = True
        elif pressed[-1].name == 'space':
            typed_text = typed_text + " "
        elif pressed[-1].name == 'backspace':
            typed_text = typed_text[:-1]
        elif "num_" in pressed[-1].name:
            typed_text = typed_text + pressed[-1].name.replace("num_", "")
        else:
            typed_text = typed_text + pressed[-1].name
        show_text.text = typed_text

        question_box.draw()
        finish_box.draw()
        show_text.draw()
        win.flip()
    return typed_text

# participant_id = screen_input("Participant ID:")
participant_id = 'test'

path = f"../02_data/data_NL_{participant_id}.csv"

if participant_id == 'test':
    test = True
    if isfile(path):
        remove(path)
else:
    test = False

if isfile(path):
    exit("Participant ID already in use.")

df = pd.DataFrame(columns=["language", "subjects", "S", "R", "rt",
                           "section", "block", "trial",
                           "mean_value", "std_values",
                           "mean", "std", "bias", "conf","confrt"])

df.to_csv(path, header=True, index=False)

## Numbers of blocks and trials

if test is True:
    nt_calibration = 64     # Number of trials in each staircase procedure block
    nb_calibration = 1      # Minimum number of staircase procedure blocks
    nt_confidence = 15
    nt_main = 25          # Number of trials in each main block
    nb_main = 3          # Number of main blocks
else:
    nt_calibration = 64     # Number of trials in each staircase procedure
    nb_calibration = 3      # Minimum number of staircase procedure blocks
    nt_confidence = 64
    nt_main = 64         # Number of trials in each main block
    nb_main = 15         # Number of main blocks

## Introduction

block_df = pd.DataFrame(columns=["language", "subjects", "S", "R", "rt",
                                 "section", "block", "trial",
                                 "mean_value", "std_values",
                                 "mean", "std", "bias", "conf","confrt"])

if intro == True:
    # Go through instructions
    ## Slide 1

    instruction_midtop.draw()
    instruction_midbottom.draw()
    win.flip()
    core.wait(continue_time)
    instruction_midtop.draw()
    instruction_midbottom.draw()
    continue_text.draw()
    win.flip()
    waitClick()

    ## Slide 2

    instruction_top.draw()
    instruction_bottom.draw()
    intro_stim_left.draw()
    intro_stim_right.draw()
    left_box.draw()
    right_box.draw()
    win.flip()
    core.wait(continue_time)
    instruction_top.draw()
    instruction_bottom.draw()
    intro_stim_left.draw()
    intro_stim_right.draw()
    left_box.draw()
    right_box.draw()
    continue_text.draw()
    win.flip()
    waitClick()

    ## Slide 3

    instruction_top.text = f"Je kan antwoorden met de [{color_keys[0].upper()}"\
        f"]-toets voor {colors_NL[0]}, of de [{color_keys[1].upper()}]-toets "\
        f"voor {colors_NL[1]}"

    instruction_bottom.text = 'Zoals je kunt zien is de taak redelijk moeilijk'\
        ', daarom zullen we starten met enkele oefentrials, om te wennen aan '\
        'de taak.'

    left_box.pos -= (0, letter_height * 0.75)
    left_box.text = f"{colors_NL[0]} = [{color_keys[0].upper()}]"
    left_box.color = colors[0]
    right_box.pos -= (0, letter_height * 0.75)
    right_box.text = f"{colors_NL[1]} = [{color_keys[1].upper()}]"
    right_box.color = colors[1]


    instruction_top.draw()
    instruction_bottom.draw()
    intro_stim_left.draw()
    intro_stim_right.draw()
    left_box.draw()
    right_box.draw()
    win.flip()
    core.wait(continue_time)
    continue_text.draw()
    instruction_top.draw()
    instruction_bottom.draw()
    intro_stim_left.draw()
    intro_stim_right.draw()
    left_box.draw()
    right_box.draw()
    win.flip()
    waitClick()


    ## Slide 4

    instruction_midtop.text = 'Je zal twee tonen horen: stijgend als je '\
        'correct bent, en dalend als je incorrect bent'
    instruction_midbottom.text = 'Deze feedback kan je gebruiken om te leren '\
        'hoe je de taak het beste uit kunt voeren'

    instruction_midtop.draw()
    instruction_midbottom.draw()
    win.flip()
    core.wait(continue_time)
    instruction_midtop.draw()
    instruction_midbottom.draw()
    continue_text.draw()
    win.flip()
    waitClick()

    ## Slide 5
    
    instruction_midtop.text = 'Bereid je voor om te beginnen met de taak.'
    instruction_midbottom.text = f"Houd je linker wijs- en middelvinger op de "\
        f"[{color_keys[0].upper()}] en [{color_keys[1].upper()}] toetsen."

    continue_text.text = continue_text_2

    instruction_midtop.draw()
    instruction_midbottom.draw()
    win.flip()
    core.wait(continue_time)
    instruction_midtop.draw()
    instruction_midbottom.draw()
    continue_text.draw()
    win.flip()
    waitClick()

    continue_text.text = continue_text_1

## Practice staircase blocks

lmlv_correct = np.array([])
block_lmlv_correct = np.array([])

hmhv_correct = np.array([])
block_hmhv_correct = np.array([])

block_d_acc = np.array([])

n = 1

matched = False

if staircase:
    b = 0
    while b < nb_calibration:
        # Create dataframe:
        block_df = pd.DataFrame(columns=["language", "subjects", "S", "R", "rt",
                                        "section", "block", "trial",
                                        "mean_value", "std_value","mean", "std",
                                        "bias", "conf", "confrt"])
        # Fill dataframe with stimulus information:
        block_df["trial"] = list(range(nt_calibration))
        block_df["subjects"] = participant_id
        block_df["language"] = "dutch"
        block_df["section"] = "staircase"
        block_df["block"] = b
        
        index_mean = np.random.binomial(1, 0.5, nt_calibration)
        index_match = np.random.binomial(1, 0.8, nt_calibration)
        index = np.array([index_mean,
                          np.where(index_match, index_mean, 1 - index_mean)])

        lmlv = (index[0] == index[1]) * (index[0] == 0)
        hmhv = (index[0] == index[1]) * (index[0] == 1)

        block_df["mean"] = low_high[index[0]]
        block_df["std"] = low_high[index[1]]
        block_df["bias"] = 0.5

        # Sample stimulus type (red/blue) from a binomial
        color_factor = np.random.binomial(1, 0.5, nt_calibration)
        polarities = color_polarity[color_factor]
        true_keys = color_keys[color_factor]
        S = block_df["S"] = colors[color_factor]

        mean_value = block_df["mean_value"] = 0.5 + polarities * means[index[0]]
        std_value = block_df["std_value"] = stds[index[1]]

        color_sample = sample(mean_value, std_value)
        correct = np.empty(nt_calibration)

        response = pd.Series()
        rt = pd.Series()

        fixation.autoDraw = True
        left_guide.autoDraw = True
        right_guide.autoDraw = True
        
        win.flip()
        core.wait(2)

        for t in range(nt_calibration):
            response[t], rt[t] = trial(color_sample[t])
            correct[t] = (response[t] == S[t])

            if response[t] == "NA":
                # please respond in time
                timeout_instruction.draw()
                win.flip()
                auditory_feedback(False)
                core.wait(1)
                win.flip()
                core.wait(0.6)
            else:
                if lmlv[t]:
                    lmlv_correct = np.append(lmlv_correct, correct[t])[-32:]
                    block_lmlv_correct = np.append(block_lmlv_correct,
                                                   correct[t])
                    lmlv_acc = np.mean(lmlv_correct)

                if hmhv[t]:
                    hmhv_correct = np.append(hmhv_correct, correct[t])[-32:]
                    block_hmhv_correct = np.append(block_hmhv_correct,
                                                   correct[t])
                    hmhv_acc = np.mean(hmhv_correct)

                if (t + 1) % 16 == 0:
                    # Check condition matching
                    d_means = means[1] - means[0]
                    d_acc = hmhv_acc - lmlv_acc # type: ignore
                    matched = abs(d_acc) < 2 / 32
                    means[0] = max(0, min(means[1],
                                          means[0] + (1 / n**0.6) * \
                                            (d_acc * abs(d_acc) * (1 - matched)\
                                             / 10) * d_means))
                    n += 1

                auditory_feedback(correct[t])
                core.wait(0.6)

        block_df["R"] = response
        block_df["rt"] = rt
        block_df["conf"] = "NA"
        block_df["confrt"] = "NA"
        block_df.to_csv(path, mode = "a", header=False, index=False)

        block_lmlv_acc = np.mean(block_lmlv_correct)
        block_hmhv_acc = np.mean(block_hmhv_correct)
        block_d_acc = np.append(block_d_acc, block_lmlv_acc - block_hmhv_acc)
        
        block_matched = abs(block_d_acc) < 10
        
        lmlv_correct_block = np.array([])
        lmlv_rt_block = np.array([])
        hmhv_correct_block = np.array([])
        hmhv_rt_block = np.array([])
        
        fixation.autoDraw = False
        left_guide.autoDraw = False
        right_guide.autoDraw = False

        # Block Summary

        instruction_midtop.text = f"Gemiddeld aantal fouten voor {colors_NL[0]}"\
            f" was: {1 - np.mean(correct[S == colors[0]]):.0%}"
        
        instruction_midbottom.text = f"Gemiddeld aantal fouten voor "\
            f"{colors_NL[1]} was: {1 - np.mean(correct[S == colors[1]]):.0%}"

        instruction_midtop.draw()
        instruction_midbottom.draw()
        continue_text.draw()
        win.flip()

        if not block_matched and nb_calibration < 6:
            nb_calibration += 1
        elif nb_calibration >= 6:
            ## Something
            instruction_midtop.text = 'Haal de proefleider erbij om verder te '\
                'gaan met het experiment. '
            instruction_midbottom.text = f'D_ACC: {", ".join(block_d_acc)}, '\
                '(c, b, esc)'
            instruction_midtop.draw()
            instruction_midbottom.draw()
            win.flip()
            core.wait(10)
            keys = kb.waitKeys(keyList=['c', 'b', 'escape'])
            if keys[-1].name == "b":
                nb_calibration += 1
            elif keys[-1].name == "escape":
                win.close()
                core.quit()
        
        b += 1
        waitClick()

## Practice confidence block

if confidence_block:
    instruction_midtop.text = "In de volgende blokken zul je na enkele trials geen feedback"\
    " meer ontvangen."
    instruction_midbottom.text = "In plaats daarvan, zul je op onderstaande schaal aangeven " \
    "hoe zeker je bent van je keuze."

    instruction_midtop.draw()
    instruction_midbottom.draw()
    intro_slider.draw()
    win.flip()
    core.wait(continue_time)
    instruction_midtop.draw()
    instruction_midbottom.draw()
    intro_slider.draw()
    continue_text.draw()
    win.flip()
    waitClick()

    instruction_top.text = "Door de muis te bewegen kun je het bolletje naar links en " \
    "naar rechts bewegen. Door te klikken bevestig je je keuze."

    instruction_midtop.autoDraw = True
    slider.draw()
    win.flip()
    core.wait(0.5)
    continue_text.autoDraw = True
    confidence_rating()
    instruction_midtop.autoDraw = False
    continue_text.autoDraw = False

    instruction_top.text = "In het komende blok kun je oefenen met de schaal."
    instruction_midtop.text = f'Eerst maak je een keuze met de "{color_keys[0].upper()}" en'\
        f' "{color_keys[1].upper()}" toetsen, daarna kun je met de schaal '\
        f' aangeven hoe zeker je bent van je keuze.'
    instruction_midbottom.text = f'Houd dus de linker wijs- en middelvinger op de '\
        f'"{color_keys[0].upper()}" en "{color_keys[1].upper()}" toets, en houd met de rechter'\
        f' hand de muis vast.'
    continue_text.text = continue_text_2

    instruction_top.draw()
    instruction_midtop.draw()
    instruction_midbottom.draw()
    win.flip()
    core.wait(continue_time)
    instruction_top.draw()
    instruction_midtop.draw()
    instruction_midbottom.draw()
    continue_text.draw()
    win.flip()
    waitClick()
    continue_text.text = continue_text_1

    # Create dataframe:
    block_df = pd.DataFrame(columns=["language", "subjects", "S", "R", "rt",
                                    "section", "block", "trial",
                                    "mean_value", "std_value","mean", "std",
                                    "bias", "conf", "confrt"])
    # Fill dataframe with stimulus information:
    block_df["trial"] = list(range(nt_confidence))
    block_df["subjects"] = participant_id
    block_df["language"] = "dutch"
    block_df["section"] = "confidence_practice"
    block_df["block"] = 0
    
    index = np.random.binomial(1, 0.5, (2, nt_confidence))

    block_df["mean"] = low_high[index[0]]
    block_df["std"] = low_high[index[1]]
    block_df["bias"] = 0.5

    # Sample stimulus type (red/blue) from a binomial
    color_factor = np.random.binomial(1, 0.5, nt_confidence)
    polarities = color_polarity[color_factor]
    true_keys = color_keys[color_factor]
    S = block_df["S"] = colors[color_factor]

    mean_value = block_df["mean_value"] = 0.5 + polarities * means[index[0]]
    std_value = block_df["std_value"] = stds[index[1]]

    color_sample = sample(mean_value, std_value)
    correct = np.empty(nt_confidence)

    response = pd.Series()
    rt = pd.Series()
    conf = pd.Series()
    confrt = pd.Series()

    fixation.autoDraw = True
    left_guide.autoDraw = True
    right_guide.autoDraw = True
    
    win.flip()
    core.wait(2)

    for t in range(nt_confidence):
        response[t], rt[t] = trial(color_sample[t])
        correct[t] = (response[t] == S[t])
        
        if response[t] == "NA":
            # please respond in time
            timeout_instruction.draw()
            win.flip()

            auditory_feedback(False)
            core.wait(1)

            conf[t] = "NA"
            confrt[t] = "NA"

            win.flip()
            core.wait(0.6)

        else:
            core.wait(0.6)

            fixation.autoDraw = False
            left_guide.autoDraw = False
            right_guide.autoDraw = False

            conf[t], confrt[t] = confidence_rating()

            fixation.autoDraw = True
            left_guide.autoDraw = True
            right_guide.autoDraw = True
            win.flip()

            core.wait(1)

    block_df["R"] = response
    block_df["rt"] = rt
    block_df["conf"] = conf
    block_df["confrt"] = confrt
    block_df.to_csv(path, mode = "a", header=False, index=False)
    
    fixation.autoDraw = False
    left_guide.autoDraw = False
    right_guide.autoDraw = False

    # Block Summary

    instruction_midtop.text = f"Het percentage fouten voor {colors_NL[0]} was:"\
        f" {1 - np.mean(correct[S == colors[0]]):.0%}"
        
    instruction_midbottom.text = f"Het percentage fouten voor {colors_NL[1]}"\
        f" was: {1 - np.mean(correct[S == colors[1]]):.0%}"

    instruction_midtop.draw()
    instruction_midbottom.draw()
    win.flip()
    core.wait(continue_time)
    instruction_midtop.draw()
    instruction_midbottom.draw()
    continue_text.draw()
    win.flip()
    waitClick()

## Main Experimental blocks

if main:
    ## Instructions
    # Slide 1
    instruction_midtop.text = f"Tot nu toe zijn er even veel " \
        f"{colors_NL_attrib[0]} als {colors_NL_attrib[1]} stimuli voorbij " \
        f"gekomen."
    instruction_midbottom.text = 'In de volgende blokken kunnen de proporties ' \
        'verschillen.'
    instruction_bottom.text = f"Je krijgt voor elk blok het percentage " \
        f"{colors_NL_attrib[0]} en {colors_NL_attrib[1]} stimuli te weten, " \
        f"deze informatie kun je gebruiken in je keuzes."

    instruction_midtop.draw()
    instruction_midbottom.draw()
    instruction_bottom.draw()
    win.flip()
    core.wait(continue_time)
    instruction_midtop.draw()
    instruction_midbottom.draw()
    instruction_bottom.draw()
    continue_text.draw()
    win.flip()
    waitClick()

    # Slide 2
    instruction_midtop.text = f"Na de informatie over het percentage " \
        f"{colors_NL[0]} / {colors_NL[1]}, begint het blok."
    instruction_midbottom.text = 'Elk blok begint met oefentrials zoals in ' \
    'de eerste blokken, daarna verdwijnt de feedbacktoon en komt de ' \
    'schaal terug om aan te geven hoe zeker je bent van je keuze. Er is geen ' \
    'tijdslimiet voor deze schaal.'
    instruction_bottom.text = f"Hou weer de linker wijs- en middelvinger op " \
    f"[{color_keys[0]}] en [{color_keys[1]}], en de rechterhand bij de muis."

    continue_text.text = continue_text_2

    instruction_midtop.draw()
    instruction_midbottom.draw()
    instruction_bottom.draw()
    win.flip()
    core.wait(continue_time)
    instruction_midtop.draw()
    instruction_midbottom.draw()
    instruction_bottom.draw()
    continue_text.draw()
    win.flip()
    waitClick()

    continue_text.text = continue_text_3

    ## Experimental Blocks
    b = 0
    bias = np.repeat([0.3, 0.7, 0.5], 5)
    np.random.shuffle(bias)
    bias_dict = {0.3: colors[0], 0.5: "none", 0.7: colors[1]}

    while b < nb_main:
        print(biastext1[bias[b]])

        instruction_midtop.text = biastext1[bias[b]]
        instruction_midbottom.text = biastext2[bias[b]]
        instruction_bottom.text = biastext3
        
        instruction_midtop.draw()
        instruction_midbottom.draw()
        instruction_bottom.draw()
        win.flip()
        core.wait(continue_time)

        instruction_midtop.draw()
        instruction_midbottom.draw()
        instruction_bottom.draw()
        continue_text.draw()
        win.flip()
        waitClick()

        # Create dataframe:
        block_df = pd.DataFrame(columns=["language", "subjects", "S", "R", "rt",
                                        "section", "block", "trial",
                                        "mean_value", "std_value","mean", "std",
                                        "bias", "conf", "confrt"])
        # Fill dataframe with stimulus information:
        block_df["trial"] = list(range(nt_main))
        block_df["subjects"] = participant_id
        block_df["language"] = "dutch"
        block_df["section"] = "main"
        block_df["block"] = 0
        
        index = np.random.binomial(1, 0.5, (2, nt_main))

        block_df["mean"] = low_high[index[0]]
        block_df["std"] = low_high[index[1]]
        block_df["bias"] = bias_dict[bias[b]]

        # Sample stimulus type (red/blue) from a binomial
        color_factor = np.random.binomial(1, bias[b], nt_main)
        polarities = color_polarity[color_factor]
        true_keys = color_keys[color_factor]
        S = block_df["S"] = colors[color_factor]

        mean_value = block_df["mean_value"] = 0.5 + polarities * means[index[0]]
        std_value = block_df["std_value"] = stds[index[1]]

        color_sample = sample(mean_value, std_value)
        correct = np.empty(nt_main)

        response = pd.Series()
        rt = pd.Series()
        conf = pd.Series()
        confrt = pd.Series()

        fixation.autoDraw = True
        left_guide.autoDraw = True
        right_guide.autoDraw = True
        
        win.flip()
        core.wait(2)

        for t in range(nt_main):
            response[t], rt[t] = trial(color_sample[t])
            correct[t] = (response[t] == S[t])
            
            if response[t] == "NA":
                # please respond in time
                timeout_instruction.draw()
                win.flip()

                auditory_feedback(False)
                core.wait(1)

                conf[t] = "NA"
                confrt[t] = "NA"

                win.flip()
                core.wait(0.6)
            elif t < 16:
                auditory_feedback(correct[t])

                conf[t] = "NA"
                confrt[t] = "NA"

                core.wait(0.6)
            else:
                core.wait(0.6)

                fixation.autoDraw = False
                left_guide.autoDraw = False
                right_guide.autoDraw = False

                conf[t], confrt[t] = confidence_rating()

                fixation.autoDraw = True
                left_guide.autoDraw = True
                right_guide.autoDraw = True
                win.flip()

                core.wait(1)

        block_df["R"] = response
        block_df["rt"] = rt
        block_df["conf"] = conf
        block_df["confrt"] = confrt
        block_df.to_csv(path, mode = "a", header=False, index=False)
        
        fixation.autoDraw = False
        left_guide.autoDraw = False
        right_guide.autoDraw = False

        # Block Summary

        instruction_midtop.text = f"Het percentage fouten voor {colors_NL[0]} was:" \
            f" {1 - np.mean(correct[S == colors[0]]):.0%}"
            
        instruction_midbottom.text = f"Het percentage fouten voor {colors_NL[1]}"\
            f" was: {1 - np.mean(correct[S == colors[1]]):.0%}"

        instruction_midtop.draw()
        instruction_midbottom.draw()
        win.flip()
        core.wait(continue_time)
        instruction_midtop.draw()
        instruction_midbottom.draw()
        continue_text.draw()
        win.flip()
        waitClick()

        b += 1


## Debriefing

if debrief:
    instruction_midtop.text = 'Je bent bij het einde van de taak beland.'
    instruction_midbottom.text = 'Hartelijk dank voor je participatie!'

    instruction_midtop.draw()
    instruction_midbottom.draw()
    win.flip()

    kb.waitKeys(maxWait=60, keyList=['escape'])

win.close()
core.quit()
