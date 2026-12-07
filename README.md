hello there
> a platformer in haskell. learning that language rn
--------------------------------------------------------------
i have done it: i created a level editor!
this now automates the process of type a level tilemap by hand.
you can add, delete, and change tiles on an infinite board using intuitive controls.
it's pretty simple, but it's still better. it doesn't load from files yet, but
it does print the LoadData on exit.
i also added keys that you need to collect before you can go through the portal.
i plan on adding checkpoints the next time i work on this project!

Controls (main):
- arrow keys to move
- q to go to level menu
- esc or use OS method to exit
- r to reset (this was removed but is now added back!)

Controls (editor):
- arrow keys to move
- 0 or space to delete a tile
- 1-7 to place a tile of that character
  - it makes more sense to those who know what they map to
- esc or use OS method (like gui, not `kill`) to exit and print data

How to run (main): it's an elf executable, so on linux:
- go to releases
- download file
- decompress using `unzip`
- `chmod +x` the executable
- `./[file]` the executable
note: that is a dash not a dot

for the editor, I insist that you build from source.
it is not quite made for all users yet.
- use `stack build edit-exe` when you have the source.
- the executable may show somewhere around
  `.stack-work/dist/.../.../build/edit-exe/edit-exe`
- it would probably already have the `+x` flag on!

---

here are the keys i added:

![keys. keys. keys.](image.png)

example level in the editor:

![alt text](image-1.png)

the data it prints is:

```hs
LoadData {_ltiles = [" 7        ","   1      ","  3 5 6  5","1    1155 ","1    21   ","1   1 1   ","14    1   ","1111111   "], _stpos = (2,2)}
```
