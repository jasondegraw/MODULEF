      SUBROUTINE LMNLDF (NUREFC,LOXN,DF)
C
C***********************************************************************
C     BUT : LEGIR LOS CARGAMENTS PER MAI D'UNA LINHA DE RARA.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER*5     TEXTE(4),TXT
      LOGICAL         LOXN(NBFRON),OC
      INTEGER         NUREFC(NBFRON)
      REAL            DF(2,NBFRON)
      COMMON /CTFINT/ CTFIN1(8),NBFRON,CTFIN2(2)
      COMMON /CTFAIO/ OC,CTFAI1(3),NUMERO
C
 1000 FORMAT (I5,A,' REFERENCIA :')
 1001 FORMAT (I5,A,' REFERENCE :')
C
      IW = IINFO ('I')
      TEXTE(1) = '-IERE'
      TEXTE(2) = '-IEME'
      IF (OC)  THEN
         TEXTE(1) = '-IERA'
         TEXTE(2) = '-ENA '
      END IF
C
      ASSIGN 1001 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      TXT = TEXTE(1)
      DO 1 I=1,NBFRON
      WRITE (IW,IFORM)  I,TXT
      NUMERO = 3
      CALL LEGENT (NUREFC(I))
      NUMERO = 4
      CALL RESPON (LOXN(I))
      NUMERO = 5
      IF (LOXN(I))  NUMERO = 6
      CALL LEGREA (DF(1,I))
      NUMERO = 7
      IF (LOXN(I))  NUMERO = 8
      CALL LEGREA (DF(2,I))
    1 TXT = TEXTE(2)
C
      END
