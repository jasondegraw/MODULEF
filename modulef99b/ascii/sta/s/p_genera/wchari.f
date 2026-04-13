      SUBROUTINE WCHARI(I,TXT)
      INTEGER I
      CHARACTER*(*) TXT
C     IMPRIME I PUIS LA CHAINE TXT
C==================================================================
      INTEGER IMPR
      integer iinfo
      external iinfo
      IMPR=IINFO('I')
      WRITE(IMPR,'(1X,I6,1X,A)')I,TXT
      END
