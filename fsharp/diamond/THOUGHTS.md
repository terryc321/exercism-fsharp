
# Thoughts on diamond

if we can make top triangle , we can make the diamond

lets say we are on a math grid X - Y axis at origin , put A there

each letter is placed on a grid A(0,0)

the left B at (-1,-1) 
the right B at (1,-1)

the left C at (-2,-2)
the right C at (2,-2)

the left D at (-3,-3)
the right D at (3,-3)

when we 'stop' lets say we stop at letter 'D' 

we need to pop that letter off and forget it

now we left with { C B A } on stack , C being first to be 

keep original x axis , 

keep increasing y axis 

C at (-2,-4)
C at (2,-4)

B at (-1,-5)
B at (1,-5)

A at (0,-6)

find minimum X value which is -3 
know A is placed on 1st row 


-3 ... +3

...A...  a
..B.B..  b
.C...C.  c
D.....D  d
.C...C.  c
..B.B..  b
...A...  a


lets say top A is (0,0)
to go south west direction (-1,-1)

theres B at (1,1)

the gap in middle goes 


```
 .A.
 B.B
C...C
```
