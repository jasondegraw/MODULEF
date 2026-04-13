      SUBROUTINE WCHARR(X,TXT)
      REAL X
      CHARACTER*(*) TXT
C     IMPRIME X PUIS LA CHAINE TXT
C==================================================================
      INTEGER IMPR
      INTEGER IINFO
      EXTERNAL IINFO
      IMPR=IINFO('I')
      WRITE(IMPR,'(1X,G13.7,1X,A)')X,TXT
      END
