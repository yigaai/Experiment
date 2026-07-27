import json 
import requests

IP = "192.168.155.5"  
PORT = "8000" 

def mark(event): 
    server = f"http://{IP}:{PORT}/api/mark" 
    mark_json = {
        "event": event
    } 
    resq = requests.post(
        url = server, 
        headers = {
            "Content-Type": "application/json"
        },  
        json = mark_json
    ) 
    
    print(resq) 


## self-defined event: 
event = "hell0, world" 
mark(event)   