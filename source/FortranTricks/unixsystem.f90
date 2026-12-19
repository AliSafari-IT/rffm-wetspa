PROGRAM unixsystem
IMPLICIT NONE
CHARACTER(LEN=60) :: cmd !string to store the Unix command
!cmd = ‘Q.txt’ ! As an example print the working directory
CALL SYSTEM(cmd)
END PROGRAM unixsystem