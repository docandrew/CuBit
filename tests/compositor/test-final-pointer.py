"""Compile Desktop's actual geometry and release assignment; reject stale-preview mutation."""
from pathlib import Path
import subprocess,tempfile
root=Path(__file__).resolve().parents[2]
s=(root/'userspace/services/desktop/main.adb').read_text()
def routine(kind,name):
 a=s.index('   '+kind+' '+name);b=s.index('   end '+name+';',a)+len('   end '+name+';');return s[a:b]
a=s.index('               newBounds :=',s.index('elsif dragMode /= DRAG_NONE and then dragSurfaceId /= 0 then'))
b=s.index(';',a)+1
release=s[a:b]
geometry='\n'.join([routine('procedure','clampSurfaceSize'),routine('function','clampWindowRect'),routine('function','previewRectFromPointer')])
prefix='''with Ada.Text_IO;
procedure Final_Pointer is
 type Rect is record x,y,w,h: Natural; end record;
 type Surface is record x,y,w,h,minW,minH,maxW,maxH: Natural; end record;
 type Pointer_Action is (DRAG_NONE,DRAG_MOVE,DRAG_RESIZE_E,DRAG_RESIZE_S,DRAG_RESIZE_SE,HIT_CLOSE,
  DRAG_RESIZE_N,DRAG_RESIZE_W,DRAG_RESIZE_NW,DRAG_RESIZE_NE,DRAG_RESIZE_SW);
 subtype SurfaceIndex is Natural range 0..0;
 type Surface_Table is array(SurfaceIndex) of Surface;
 type Surface_Store is record Surfaces: Surface_Table := (0 => (98,82,808,636,120,80,0,0)); end record;
 store: Surface_Store;
 idx: Integer := 0;
 fbWidth: Natural := 1024; fbHeight: Natural := 768;
 -- The work area above a 50-pixel Deskbar; the client below a 34-pixel title.
 CLIENT_INSET_TOP: constant Natural := 34;
 function windowWorkArea(R: Rect) return Rect is ((0,0,fbWidth,fbHeight-50));
 cursorX,cursorY,dragOffsetX,dragOffsetY: Natural := 0;
 dragMode: Pointer_Action := DRAG_NONE;
 dragPreviewRect: Rect := (98,82,808,636);
 newBounds: Rect;
'''
suffix='''
 procedure Release is begin
 RELEASENODE
 end Release;
begin
 -- One final motion arriving on release, without an intermediate preview.
 cursorX:=850;cursorY:=670;dragMode:=DRAG_RESIZE_SE;Release;
 pragma Assert(newBounds=(98,82,752,588));
 dragMode:=DRAG_RESIZE_E;Release;pragma Assert(newBounds=(98,82,752,636));
 dragMode:=DRAG_RESIZE_S;Release;pragma Assert(newBounds=(98,82,808,588));
 -- Release moves must honor final position even after an earlier preview.
 dragMode:=DRAG_MOVE;dragOffsetX:=20;dragOffsetY:=10;
 cursorX:=140;cursorY:=110;Release;pragma Assert(newBounds=(120,100,808,636));
 -- Existing minimum/maximum and screen clamps remain authoritative.
 dragMode:=DRAG_RESIZE_SE;cursorX:=0;cursorY:=0;Release;
 pragma Assert(newBounds=(98,82,120,80));
 store.Surfaces(0).maxW:=900;store.Surfaces(0).maxH:=700;
 cursorX:=2000;cursorY:=2000;Release;pragma Assert(newBounds=(98,68,900,700));
 -- 8-way resize: top, left, and top-left/top-right/bottom-left corners keep opposite edges anchored.
 store.Surfaces(0):=(98,82,808,636,120,80,0,0);
 dragOffsetX:=2;dragOffsetY:=2;
 cursorX:=52;cursorY:=32;dragMode:=DRAG_RESIZE_NW;Release;
 pragma Assert(newBounds=(50,30,856,688) and then newBounds.x+newBounds.w=906 and then newBounds.y+newBounds.h=718);
 dragMode:=DRAG_RESIZE_N;Release;
 pragma Assert(newBounds=(98,30,808,688) and then newBounds.y+newBounds.h=718);
 dragMode:=DRAG_RESIZE_W;Release;
 pragma Assert(newBounds=(50,82,856,636) and then newBounds.x+newBounds.w=906);
 cursorX:=850;cursorY:=32;dragMode:=DRAG_RESIZE_NE;Release;
 pragma Assert(newBounds=(98,30,752,688) and then newBounds.y+newBounds.h=718);
 cursorX:=52;cursorY:=670;dragMode:=DRAG_RESIZE_SW;Release;
 pragma Assert(newBounds=(50,82,856,588) and then newBounds.x+newBounds.w=906);
 -- Clamping at minW/minH while resizing NW keeps right/bottom edge anchored.
 cursorX:=900;cursorY:=710;dragMode:=DRAG_RESIZE_NW;Release;
 pragma Assert(newBounds=(786,638,120,80) and then newBounds.x+newBounds.w=906 and then newBounds.y+newBounds.h=718);
 Ada.Text_IO.Put_Line("FINAL-POINTER: PASS 12 release geometry cases (8-way resize)");
end Final_Pointer;
'''
with tempfile.TemporaryDirectory(prefix='final-pointer-') as td:
 d=Path(td);(d/'test.gpr').write_text('''project Test is
 for Source_Dirs use ("."); for Object_Dir use "obj"; for Exec_Dir use ".";
 for Main use ("final_pointer.adb");
 package Compiler is for Default_Switches("Ada") use ("-gnat2022","-gnata","-gnato","-O2"); end Compiler;
 end Test;''')
 for negative in (False,True):
  node='newBounds := clampWindowRect (store.Surfaces (SurfaceIndex (idx)), dragPreviewRect);' if negative else release
  (d/'final_pointer.adb').write_text(prefix+geometry+suffix.replace('RELEASENODE',node))
  subprocess.run(['gprbuild','-q','-p','-P',str(d/'test.gpr')],check=True)
  r=subprocess.run([str(d/'final_pointer')],capture_output=True,text=True)
  if negative:
   assert r.returncode!=0 and 'ASSERTION_ERROR' in r.stderr,r
   print('FINAL-POINTER: rejected original stale-preview release')
  else:
   assert r.returncode==0,r.stderr
   print(r.stdout,end='')
