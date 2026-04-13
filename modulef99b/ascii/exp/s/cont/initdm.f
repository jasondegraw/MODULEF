      SUBROUTINE INITDM (NUREF,SREF)
C
C***********************************************************************
C     BUT : NEUTRALISACION DE LAS REFERENCIAS UTILISADAS PER DESCRIURE
C           LO CONTACTE PER QUE POSQUESSEN PAS ESTRE UTILISADAS MAI.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      INTEGER         NUREF(*),SREF(NOE)
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2(3),NBZC,CTFPA3(9)
C
      IF (NBZC.GT.0)  THEN
         DO 1 I=1,NBZC
         NUMREF = NUREF(I)
         DO 1 J=1,NOE
         IF (SREF(J).EQ.NUMREF)  SREF(J) = -SREF(J)
    1    CONTINUE
      END IF
C
      END
