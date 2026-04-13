      SUBROUTINE RECODL (NUMREF,NUMX,NUMY,IDLXY)
C
C***********************************************************************
C     BUT : RECONAISSE LO D.-L. TANCAT PER UNA REFERENCIA BALHADA.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER         NUMX(*),NUMY(*)
      COMMON /CTFMMG/ IBID2,CTFMM1(6),NBRFX,NBRFY,CTFMM2(2)
C
      IDLXY = 0
      DO 1 I=1,NBRFX
      IF (NUMX(I).EQ.NUMREF)  THEN
         IDLXY = 1
         GOTO 2
      END IF
    1 CONTINUE
    2 DO 3 I=1,NBRFY
      IF (NUMY(I).EQ.NUMREF)  THEN
         IDLXY = IDLXY + 10
         RETURN
      END IF
    3 CONTINUE
C
      END
