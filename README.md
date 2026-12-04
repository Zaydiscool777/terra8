hello there
> a platformer in haskell. learning that language rn
--------------------------------------------------------------
...

Controls (main):
- arrow keys to move
- q to go to level menu
- esc or use OS method to exit
- r to reset (this was removed but is now added back!)

Controls (editor):
- arrow keys to move
- 0 to delete a tile
- 1-6 to place a tile of that character
  - it makes more sense to those who know what they map to

How to run: it's an elf executable, so on linux:
- go to releases
- download file
- decompress using `unzip`
- `chmod +x` the executable
- `./[file]` the executable
- Esc or close button to close
note: that is a dash not a dot

for the editor, I insist that you build from source.
it is not made for users yet.
- use `stack build terra:exe:edit-exe` when you have it.
- it may show somewhere around `.stack-work/dist/.../.../build/edit-exe/edit-exe`

---

i added two more types to the ones in terra4:

```hs
data LoadData = LoadData {
  ltiles :: [[Char]],
  stpos :: (Int, Int)
}

data Chlvl =
  Next
  | LevelsEnd
  | Continue
```

now the level data list is made up of tuples that
are *isomoprhic* to `LoadData`. fancy word.
`Chlvl` is just a more friendly enumeration of actions to take
on whether to change the level.

![enemy](image.png)

oh yeah, i also changed the texture of the player
(which also acts as an enemy texture)
to be hand-drawn instead!

![enemies](image-1.png)

there are two ways to solve this level (if you can do it both, then you are a true tester!):

![there are two ways to solve this level](image-2.png)

<!-- stack exec -- runghc -isrc -iapp app/Pretest.hs -->
