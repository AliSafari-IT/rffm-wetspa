PROGRAM getenviron
IMPLICIT NONE
CHARACTER(LEN=30) :: user_name
CALL GETENV(‘USER’, user_name)
write(*,*) user_name
END PROGRAM getenviron