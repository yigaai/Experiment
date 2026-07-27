
## =============== Begin experiment: =================  

## Import libraries: 
import math
import pandas as pd  
from psychopy import event, core  


## Set clock & read file: 
clickClock = core.Clock() 
alltargets = pd.read_excel("targets") 


## ============== Begin routine: ====================  

## Initialization:  
mousePressed = False 
clickedStep = None 
clickedDistance = None  
clickClock.reset() 


## ================= Each frame: ====================  

buttons = mouse.getPressed() 

if buttons[0] and not mousePressed: 
    mousePressed = True 
    mx, my = mouse.getPos()  
    rt = clickClock.getTime()   
    clickedStep = None 
    clickedDistance = None 

    for i, row in iterrows(allTargets): 
        tarrgetStep = row["step"] 
        targetX = row["tx"] 
        targetY = row["ty"] 
        targetR = row["radius"] 

        distance = math.sqrt(
            (mx-targetX) **2 + 
            (my-targetY) **2 
        ) 

        if distance <= targetR: 
            clickedStep = targetStep 
            clickedDistance = distance  
            break 

    if clickedStep is None: 
        accuracy = 0 
    if int(clickedStep) == int(step): 
        accuracy = 1 
    else:
        accuracy = 0 


## ================= End Routine ===================  
    thisExp.addData("clickedStep", clickedStep) 
    thisExp.addData("accuracy", accuracy) 
    thisExp.addData("clickX", mx) 
    thisExp.addData("clickY", my)
    thisExp.addData("distance", clickedDistance) 
    thisExp.addData("RT", rt) 
    
    continueRoutine = False 


if "escape" in event.getKeys(): 
    core.quit()    