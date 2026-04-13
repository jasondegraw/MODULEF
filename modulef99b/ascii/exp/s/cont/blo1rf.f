      SUBROUTINE BLO1RF (NUMX,NUMY,SREF,NBLOCS,ITRAV)
C
C***********************************************************************
C     BUT : DESCRIPCION PER REFERENCIAS DE LAS CONDICIONS ALS LIMITS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      CHARACTER*5     TEXTE(4),TXT
      LOGICAL         OC
      INTEGER         ITRAV(*),NBLOCS(2,*),NUMX(*),NUMY(*),SREF(NOE)
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2(13)
      COMMON /CTFMMG/ CTFMM1(7),NBRFX,NBRFY,CTFMM2(2)
      COMMON /CTFAIO/ OC,CTFAI1(3),NUMERO
C
 1000 FORMAT (/'  REFERENCIA DEL TANCATGE EN X :'/'  ----------')
 1001 FORMAT (/'  REFERENCE DU BLOCAGE EN X :'/'  ---------')
 1002 FORMAT (/'  REFERENCIAS DE LOS TANCATGES EN X :'/'  -----------')
 1003 FORMAT (/'  REFERENCES DES BLOCAGES EN X :'/'  ----------')
 1004 FORMAT (I5,A,' REFERENCIA DE TANCATGE :'/11X,'----------')
 1005 FORMAT (I5,A,' REFERENCE DE BLOCAGE :'/11X,'---------')
 1006 FORMAT (/'  REFERENCIA DEL TANCATGE EN Y :'/'  ----------')
 1007 FORMAT (/'  REFERENCE DU BLOCAGE EN Y :'/'  ---------')
 1008 FORMAT (/'  REFERENCIAS DE LOS TANCATGES EN Y :'/'  -----------')
 1009 FORMAT (/'  REFERENCES DES BLOCAGES EN Y :'/'  ----------')
C
      IW = IINFO ('I')
      IF (OC)  THEN
         TEXTE(1) = '-IERA'
         TEXTE(2) = '-ENA '
      ELSE
         TEXTE(1) = '-IERE'
         TEXTE(2) = '-IEME'
      END IF
C
C - - TANCATGES SUS LO PRIMIER GRAS DE LIBERTAT (X)
C
      IF (NBRFX.GT.0)  THEN
         IF (NBRFX.EQ.1)  THEN
            ASSIGN 1001 TO IFORM
            IF (OC)  ASSIGN 1000 TO IFORM
         ELSE
            ASSIGN 1003 TO IFORM
            IF (OC)  ASSIGN 1002 TO IFORM
         END IF
         WRITE (IW,IFORM)
         NUMERO = 3
         IF (NBRFX.EQ.1)  THEN
            CALL LEGENT (NUMX(1))
         ELSE
            TXT = TEXTE(1)
            ASSIGN 1005 TO IFORM
            IF (OC)  ASSIGN 1004 TO IFORM
            DO 1 I=1,NBRFX
            WRITE (IW,IFORM)  I,TXT
            CALL LEGENT (NUMX(I))
    1       TXT = TEXTE(2)
         END IF
      END IF
C
C - - TANCATGES SUS LO SEGOND GRAS DE LIBERTAT (Y)
C
      IF (NBRFY.GT.0)  THEN
         IF (NBRFY.EQ.1)  THEN
            ASSIGN 1007 TO IFORM
            IF (OC)  ASSIGN 1006 TO IFORM
         ELSE
            ASSIGN 1009 TO IFORM
            IF (OC)  ASSIGN 1008 TO IFORM
         END IF
         WRITE (IW,IFORM)
         NUMERO = 3
         IF (NBRFY.EQ.1)  THEN
            CALL LEGENT (NUMY(1))
         ELSE
            TXT = TEXTE(1)
            ASSIGN 1005 TO IFORM
            IF (OC)  ASSIGN 1004 TO IFORM
            DO 2 I=1,NBRFY
            WRITE (IW,IFORM)  I,TXT
            CALL LEGENT (NUMY(I))
    2       TXT = TEXTE(2)
         END IF
      END IF
C
      CALL VEBLXY (SREF,NUMX,NUMY,NBLOCS,ITRAV)
C
      END
