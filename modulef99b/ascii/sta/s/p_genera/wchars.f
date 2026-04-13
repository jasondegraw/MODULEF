      SUBROUTINE WCHARS(TXT)
      CHARACTER*(*) TXT
C     IMPRIME LA CHAINE TXT
C==================================================================
      INTEGER IMPR
      EXTERNAL IINFO
      INTEGER IINFO

      IMPR=IINFO('I')
      WRITE(IMPR,*)TXT
      END
