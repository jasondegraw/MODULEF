      SUBROUTINE NBIP (N)
C
*********** NON PORTABLE VAX - VMS *************************************
C     BUT : PRODUIRE A L'ECRAN UNE SERIE DE N 'BIP'(S).
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA, MARSEILLE  JUIN 1989           :
C-----------------------------------------------------------------------
C
      CHARACTER*1 CLOCHE
      IMPRIM=IINFO ('I')
      CLOCHE=CHAR (7)
      DO 1 I=1,N
      WRITE (IMPRIM,*)  CLOCHE
    1 CONTINUE
      END
