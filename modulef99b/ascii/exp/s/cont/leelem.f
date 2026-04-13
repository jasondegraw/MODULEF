      SUBROUTINE LEELEM (LINDIC,INDIC)
C
C***********************************************************************
C     BUT : CAUSIDA DE LOS ELEMENTS PER IMPRIMIR LAS CONSTRENCHAS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER*3     TXT
      LOGICAL         OC
      INTEGER         INDIC(LINDIC)
      COMMON /CTFAIO/ OC,CTFAI1(4)
C
C - - FORMATS
C
 1000 FORMAT (/'  * ELEMENT CAUSIT :')
 1001 FORMAT (/'  * ELEMENT CHOISI :')
 1002 FORMAT (/'  *',I3,'-I',A,' ELEMENT CAUSIT :')
 1003 FORMAT (/'  *',I3,'-I',A,' ELEMENT CHOISI :')
C
      IW = IINFO ('I')
C
      IF (LINDIC.EQ.1)  THEN
         ASSIGN 1001 TO IFORM
         IF (OC) ASSIGN 1000 TO IFORM
         WRITE (IW,IFORM)
         CALL LEGENT (INDIC(1))
      ELSE
         ASSIGN 1003 TO IFORM
         IF (OC) ASSIGN 1002 TO IFORM
         TXT = 'ER '
         DO 1 I=1,LINDIC
         WRITE (IW,IFORM) I,TXT
         CALL LEGENT (INDIC(I))
    1    TXT = 'EME'
      END IF
C
      END
