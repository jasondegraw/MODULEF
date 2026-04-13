c---------------------------------------------------------------
      SUBROUTINE OUTTI2(INAM,ITAB,N,M)
      character*(*) inam
      INTEGER ITAB(N,M)
      do 1 J=1,M
       PRINT*,(' ',INAM,'(',I,',',J,') = ',ITAB(I,J),I=1,N)
1     continue
      RETURN
      END
