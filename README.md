# DCCrossrenderer-to-paslibVLC
  
  
A try to get dccrossrenderer connected to paslibvlc...not working fully (maybe some of you can get it running)

# InternalCrossfadingFilter

Just a quick experiment I played around with...    

[![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/LaMitaOne/DCCrossrenderer-to-paslibVLC)
   

**Goal:**  
Hook the DCCrossrenderer / DSP-worx crossfading logic directly to PasLibVLC without any ActiveX/COM   
    
**What works:**  
- The connection from PasLibVLC → custom DirectSound buffer works  
- Audio comes through, format changes are detected, buffer is recreated

**What doesn’t work (at all):**  
- Fade-out before pause → never happens, instant stop with pop  
- Fade-out only starts after next play  
- Pause/resume/seek problems  
    
vlccrossfader folder version...this one now slowly getting usable ...     
    
  
