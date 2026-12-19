   USE DFLIB
      LOGICAL              statusmode
      TYPE (windowconfig)  myscreen
      COMMON               myscreen
  !
  !   Set the screen to the best resolution and maximum number of
  !   available colors.
      myscreen.numxpixels  = -1
      myscreen.numypixels  = -1
      myscreen.numtextcols = -1
      myscreen.numtextrows = -1
      myscreen.numcolors   = -1
      myscreen.fontsize    = -1
      myscreen.title       = " "C
 CLEARSCREEN= 10,20

      END
 

