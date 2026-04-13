      SUBROUTINE VEBLXY (SREF,NUMX,NUMY,NBLOCS,ITRAV)
C
C***********************************************************************
C     BUT : VERIFICACION DE COERENCIA DE LAS REFERENCIAS DE TANCATGE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1990                :
C-----------------------------------------------------------------------
C
      LOGICAL         OC
      INTEGER         ITRAV(*),NBLOCS(2,*),NUMX(*),NUMY(*),SREF(NOE)
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2,NB,CTFPA3(11)
      COMMON /CTFMMG/ CTFMM1(7),NBRFX,NBRFY,CTFMM2(2)
      COMMON /CTFAIO/ OC,CTFAI1(3),NUMERO
C
 1000 FORMAT (/10X,62(1H-)/10X,'REFERENCIA',I3,'  TANCATGE EN X'/10X,'TI
     .ERA DE LOS NOSES AGUENT AQUELA REFERENCIA :'/(10X,14I5))
 1001 FORMAT (/10X,62(1H-)/10X,'REFERENCE',I3,'  BLOCAGE EN X'/10X,'LIST
     .E DES NOEUDS AYANT CETTE REFERENCE :'/(10X,14I5))
 1002 FORMAT (/10X,62(1H-)/10X,'LA REFERENCIA',I3,'  ES PAS LIURA...')
 1003 FORMAT (/10X,62(1H-)/10X,'LA REFERENCE',I3,'  N''EST PAS LIBRE...'
     .)
 1004 FORMAT (/10X,62(1H-)/10X,'REFERENCIA',I3,'  TANCATGE EN Y'/10X,'TI
     .ERA DE LOS NOSES AGUENT AQUELA REFERENCIA :'/(10X,14I5))
 1005 FORMAT (/10X,62(1H-)/10X,'REFERENCE',I3,'  BLOCAGE EN Y'/10X,'LIST
     .E DES NOEUDS AYANT CETTE REFERENCE :'/(10X,14I5))
C
      IW = IINFO ('I')
      CALL VTZERO (2*NOE,NBLOCS)
C
      NUMERO = 4
      NB     = 0
      IF (NBRFX.GT.0)  THEN
         DO 3 IREF=1,NBRFX
    1    NBRE = 0
         NUMREF = NUMX(IREF)
         DO 2 I=1,NOE
         IF (NUMREF.EQ.SREF(I))  THEN
            NBRE         = NBRE + 1
            NB           = NB + 1
            ITRAV(NBRE)  = I
            NBLOCS(1,NB) = I
            NBLOCS(2,NB) = 1
         END IF
    2    CONTINUE
         IF (NBRE.GT.0)  THEN
            ASSIGN 1001 TO IFORM
            IF (OC)  ASSIGN 1000 TO IFORM
            WRITE (IW,IFORM)  NUMREF,(ITRAV(I),I=1,NBRE)
            WRITE (IW,'(/10X,62(1H-))')
         ELSE
            ASSIGN 1003 TO IFORM
            IF (OC)  ASSIGN 1002 TO IFORM
            WRITE (IW,IFORM)  NUMREF
            CALL LEGENT (NUMX(IREF))
            GOTO 1
         END IF
    3    CONTINUE
      END IF
C
      NB0 = NB
      IF (NBRFY.GT.0)  THEN
         DO 8 IREF=1,NBRFY
    4    NBRE = 0
         NUMREF = NUMY(IREF)
         DO 7 I=1,NOE
         IF (NUMREF.EQ.SREF(I))  THEN
            NBRE        = NBRE+1
            ITRAV(NBRE) = I
            INDEX = 0
            DO 5 J=1,NB0
            IF (NBLOCS(1,J).EQ.I)  THEN
               INDEX = J
               GOTO 6
            END IF
    5       CONTINUE
    6       IF (INDEX.EQ.0)  THEN
               NB           = NB + 1
               NBLOCS(1,NB) =  I
               NBLOCS(2,NB) = 10
            ELSE
               NBLOCS(2,INDEX) = 11
            END IF
         END IF
    7    CONTINUE
         IF (NBRE.GT.0)  THEN
            ASSIGN 1005 TO IFORM
            IF (OC)  ASSIGN 1004 TO IFORM
            WRITE (IW,IFORM)  NUMREF,(ITRAV(I),I=1,NBRE)
            WRITE (IW,'(/10X,62(1H-))')
         ELSE
            ASSIGN 1003 TO IFORM
            IF (OC)  ASSIGN 1002 TO IFORM
            WRITE (IW,IFORM)  NUMREF
            CALL LEGENT (NUMY(IREF))
            GOTO 4
         END IF
    8    CONTINUE
      END IF
C
      END
