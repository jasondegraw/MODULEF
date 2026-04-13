      SUBROUTINE RECOXY (NUMREF,NOFR,IDLX,IDLY)
C
C***********************************************************************
C     BUT : RECONNAISSANCE DES DEGRES DE LIBERTE BLOQUES POUR UNE
C           REFERENCE DE CONDITIONS AUX LIMITES DONNEE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER         NOFR(2,NBFR)
      COMMON /CTFMMG/ IBID2,CTFMM1(9),NBFR
C
      IDLX = 0
      IDLY = 0
      DO 1 I=1,NBFR
      IF (NOFR(1,I).EQ.NUMREF)  THEN
         IF (NOFR(2,I).EQ.1)  THEN
            IDLX = 1
         ELSE
            IDLY = 1
         END IF
      END IF
    1 CONTINUE
C
      END
