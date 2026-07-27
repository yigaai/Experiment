
## =============== Begin Experiment =================  
from psychopy import parallel, core 
port = parallel.ParallelPort(address = 0x3FF8) 
port.setData(0)         
## 低电平，防止上一次的电压残留影响这一次的trigger判断 


## =============== Begin Routine ===================== 
## 重置标志位，确保每一个trial的trigger只发射一次  
stim_onset_sent = False      
stim_offset_sent = False    
trigger_value = 0            
trigger_onset_time = None    
trigger_offset_time = None  


## ================= Each Frame ====================  
if stimulus.status == STARTED and not stim_onset_sent: 
    trigger_onset_time = core.getTime()      
    trigger_value = 10 + int(Condition)             
    port.setData(trigger_value)   
    stim_onset_sent = True 
    
    
if stimulus.status == FINISHED and not stim_offset_sent:                                       
    trigger_offset_time = core.getTime()                  
    port.setData(19)
    stim_offset_sent = True


## ================== End Routine ==================== 
port.setData(0)

thisExp.addData('stim_onset_trigger', trigger_value)
thisExp.addData('stim_onset_time', trigger_onset_time)
thisExp.addData('stim_offset_time', trigger_offset_time)

