      SUBROUTINE INITDL (NUMX,NUMY,SREF)
C
C***********************************************************************
C     BUT : NEUTRALISACION DE LAS REFERENCIAS UTILISADAS PER DESCRIURE
C           LAS C.-L. PER QUE POSQUESSEN PAS ESTRE UTILISADAS MAI.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      INTEGER         NUMX(*),NUMY(*),SREF(NOE)
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2(13)
      COMMON /CTFMMG/ IBID2,CTFMM1(6),NBRFX,NBRFY,CTFMM2(2)
C
      IF (NBRFX.GT.0)  THEN
         DO 1 I=1,NBRFX
         NUMREF = NUMX(I)
         DO 1 J=1,NOE
         IF (SREF(J).EQ.NUMREF)  SREF(J) = -SREF(J)
    1    CONTINUE
      END IF
C
      IF (NBRFY.GT.0)  THEN
         DO 2 I=1,NBRFY
         NUMREF = NUMY(I)
         DO 2 J=1,NOE
         IF (SREF(J).EQ.NUMREF)  SREF(J) = -SREF(J)
    2    CONTINUE
      END IF
C
      END
