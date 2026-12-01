hey there
> a platformer in haskell. learning that language rn
--------------------------------------------------------------
i supposed i was a little tired, but i still got some good features added.
what i did this time was add enemies to the game. they, too, interact with
gravity and the walls the player already interacts with, since i used the
same function to modify both of their positions and velocities.
however, in addition, they also have their own set of walls that they interact
with, but not you. the most important consequence of this is
that they don't fall off of levels, but it also means that there can now be
safe zones around the player where enemies can't cross, and enemies
can even look as if they're floating, by using the enemy walls as floors.
of course, if you touch them, the level restarts, although there is something
peculiar about that: currently, i am using `checkCollisionRecs` to check for
enemy collision with the player, but it differs from the walls' `block` in that
it doesn't account for velocity, and especially not having enough velocity for
a player to pass through an enemy if they move towards eachother. it still
works most of the time, but this is a thing for me to keep in mind for later.

Controls:
- arrow keys to move
- q to go to level menu
- esc or use OS method to exit
- r to reset (this was removed but is now added back!)

How to run: it's an elf executable, so on linux:
- go to releases
- download file
- decompress using `unzip`
- `chmod +x` the executable
- `./[file]` the executable
- Esc or close button to close
note: that is a dash not a dot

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
