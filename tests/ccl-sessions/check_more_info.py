"""Check actual Workbench frames captured by the Linux SDL driver."""
from pathlib import Path
import sys
from PIL import Image, ImageChops

root = Path(sys.argv[1])
start = len((Path(__file__).parent.parent/'ccl-badges/more-info.ccl').read_text().strip()) + 2

def shot(i):
    return Image.open(root / f'frame-{start+i:02}.bmp').convert('RGB')

def changed(i, j, box):
    return ImageChops.difference(shot(i).crop(box), shot(j).crop(box)).getbbox()

tip = (975, 84, 1200, 121)
modal = (370, 167, 835, 389)
source = (265, 150, 895, 456)
assert changed(0, 1, tip), "hover deadline did not paint tooltip"
assert not changed(0, 2, tip), "press did not dismiss tooltip"
assert changed(0, 3, modal), "click did not open help"
assert not changed(3, 4, source), "text reached the editor under the modal"
assert not changed(3, 6, modal), "outside click reached the file toolbar"
assert not changed(0, 7, source), "Escape did not restore the editor"
assert changed(0, 9, tip), "Tab did not show the keyboard tooltip"
assert not changed(3, 10, modal), "Enter did not open the same dialog"
assert not changed(3, 11, modal), "Tab escaped the dialog"
assert not changed(0, 12, source), "Enter did not restore the editor"
print("PASS CCL hover, modal, keyboard focus, isolation and dismissal")
