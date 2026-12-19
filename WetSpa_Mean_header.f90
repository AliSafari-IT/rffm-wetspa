!========================================================================!
SUBROUTINE HEADER(nrows,ncols,NSUBS,WetSpa_WrkDir)
!	calculate number of subWatersheds and number of cells

DO I=1,6
	read (1,*) 
END DO

DO I=1,nrows
	read (1,*) (Watershed(i,j),j=1,ncols)
	do j=1,ncols
		if (Watershed(i,j)>0) then
			NSUBS=MAX(NSUBS,Watershed(i,j))
		end if
	END DO
END DO
CLOSE (1)

PRINT*, '.. '

RETURN
END

!========================================================================!
