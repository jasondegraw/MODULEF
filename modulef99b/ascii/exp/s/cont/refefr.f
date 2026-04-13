      SUBROUTINE REFEFR (NUREF,NZNONF,NUREFF)
C
C***********************************************************************
C     BUT : TIERA DE LAS REFERENCIAS DE FRETAMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1990                :
C-----------------------------------------------------------------------
C
      INTEGER         NUREF(NBZC),NUREFF(NBZF),NZNONF(NDIFF)
      COMMON /CTFPAR/ CTFPA1(5),NBZC,NBZF,CTFPA2(8)
      COMMON /CTFINT/ IBID1,CTFIN1(9),NDIFF
C
      NBRE = 0
      DO 3 I=1,NBZC
      NUMREF = NUREF(I)
      INDIC = 0
      DO 1 J=1,NDIFF
      IF (NZNONF(J).EQ.NUMREF)  THEN
         INDIC = 1
         GOTO 2
      END IF
    1 CONTINUE
    2 IF (INDIC.EQ.0)  THEN
         NBRE = NBRE+1
         NUREFF(NBRE) = NUMREF
      END IF
    3 CONTINUE
      IF (NBRE.NE.NBZF)  CALL ARRET (200)
C
      END
