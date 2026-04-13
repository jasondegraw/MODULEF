c---------------------------------------------------------------
      SUBROUTINE OUTTR2(INAM,iTAB,N,M)
      character*(*) inam
      real itab(n,m)
      do 1 J=1,M
       PRINT*,(' ',INAM,'(',I,',',J,') = ',ITAB(I,J),I=1,N)
1     continue
      RETURN
      END
