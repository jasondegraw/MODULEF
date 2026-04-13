      SUBROUTINE BLO2IS (NUREF,VBNNR,NUND,VBNNN,NUMX,NUMY,SREF,
     .                   NBLOCS,ITRAV)
C
C***********************************************************************
C     BUT : DESCRIPCION COMPLEMENTARIA DE LAS CONDICIONS ALS LIMITS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      CHARACTER*5     TEXTE(4),TXT
      LOGICAL         CLIMNN,OC
      INTEGER         ITRAV(*),NBLOCS(2,*),NUMX(*),NUMY(*),NUND(*),
     .                NUREF(*),SREF(*)
      REAL            VBNNN(2,*),VBNNR(2,*)
      COMMON /CTFPAR/ CTFPA1(3),NB,CTFPA2(11)
      COMMON /CTFLOG/ CTFLO1(14),CLIMNN
      COMMON /CTFINT/ CTFIN1(9),NBCLRF,NBNDBL
      COMMON /CTFMMG/ CTFMM1(7),NBRFX,NBRFY,CTFMM2(2)
      COMMON /CTFAIO/ OC,CTFAI1(3),NUMERO
C
 1000 FORMAT (//10X,'DESCRIPCION DE LOS DESPLACAMENTS IMPAUSATS'/10X,'PE
     .R NUMEROS DE REFERENCIA :'/)
 1001 FORMAT (//10X,'DESCRIPTION DES DEPLACEMENTS IMPOSES'/10X,'PAR NUME
     .ROS DE REFERENCE :'/)
 1002 FORMAT (//10X,'DESCRIPCION DE LAS CONDICIONS ALS LIMITS'/10X,'DEGR
     .A DE LIBERTAT PER DEGRA DE LIBERTAT, ISOLADAMENT :'/)
 1003 FORMAT (//10X,'DESCRIPTION DES CONDITIONS AUX LIMITES'/10X,'DEGRE
     . - DE LIBERTE PAR DEGRE DE LIBERTE, ISOLEMENT :'/)
 1004 FORMAT (I10,A,' D.-L. TANCAT :')
 1005 FORMAT (I10,A,' D.-L. BLOQUE :')
C
      IW = IINFO ('I')
      TEXTE(1) = '-IER '
      TEXTE(2) = '-IEME'
      IF (OC)  TEXTE(2) = '-EN  '
C
C - - DESPLACAMENTS NON NULS IMPAUSATS PER REFERENCIAS
C
      IF (NBCLRF.GT.0)  THEN
         ASSIGN 1001 TO IFORM
         IF (OC)  ASSIGN 1000 TO IFORM
         WRITE (IW,IFORM)
         DO 3 I=1,NBCLRF
         VBNNR(1,I) = 1.E15
         VBNNR(2,I) = 1.E15
         NUMERO = 3
         CALL LEGENT (NUREF(I))
         CALL RECODL (NUREF(I),NUMX,NUMY,IDLXY)
         IF (IDLXY.EQ.1 .OR. IDLXY.EQ.11) THEN
            NUMERO = 4
            CALL LEGREA (VBNNR(1,I))
         END IF
         IF (IDLXY.GE.10)  THEN
            NUMERO = 5
            CALL LEGREA (VBNNR(2,I))
         END IF
    3    CONTINUE
C
         CALL IMPR00 (SREF,NUREF,VBNNR,ITRAV)
      END IF
C
C - - DESPLACAMENTS NON NULS IMPAUSATS PER DEGRAS DE LIBERTAT ISOLATS
C
      IF (NBNDBL.GT.0)  THEN
         ASSIGN 1003 TO IFORM
         IF (OC)  ASSIGN 1002 TO IFORM
         WRITE (IW,IFORM)
         TXT = TEXTE(1)
         ASSIGN 1005 TO IFORM
         IF (OC)  ASSIGN 1004 TO IFORM
         DO 5 I=1,NBNDBL
         WRITE (IW,IFORM)  I,TXT
    4    NUMERO = 6
         CALL LEGENT (NUND(I))
         NUMERO = 7
         CALL LEGENT (IDL)
         IF (IDL.LT.1 .OR. IDL.GT.2)  GOTO 4
         VBNNN(1,I) = 1.E15
         VBNNN(2,I) = 1.E15
         IF (IDL.EQ.1)  THEN
            NUMERO = 4
            CALL LEGREA (VBNNN(1,I))
         ELSE
            NUMERO = 5
            CALL LEGREA (VBNNN(2,I))
         END IF
    5    TXT  = TEXTE(2)
C
         NB0 = NB
         DO 8 I=1,NBNDBL
         NOD = NUND(I)
         INDEX = 0
         DO 6 J=1,NB0
         IF (NBLOCS(1,J).EQ.NOD)  THEN
            INDEX = J
            GOTO 7
         END IF
    6    CONTINUE
    7    IF (INDEX.EQ.0)  THEN
            NB           = NB + 1
            NBLOCS(1,NB) = NOD
            IF (VBNNN(1,I).LT.1.E15)  NBLOCS(2,NB) = 1
            IF (VBNNN(2,I).LT.1.E15)  NBLOCS(2,NB) = NBLOCS(2,NB) + 10
         ELSE
            IF (VBNNN(1,I).LT.1.E15)  THEN
               IF (NBLOCS(2,INDEX).EQ.10)
     .                            NBLOCS(2,INDEX) = NBLOCS(2,INDEX) +  1
            END IF
            IF (VBNNN(2,I).LT.1.E15)  THEN
               IF (NBLOCS(2,INDEX).EQ.1)
     .                            NBLOCS(2,INDEX) = NBLOCS(2,INDEX) + 10
            END IF
         END IF
    8    CONTINUE
C
         CALL IMPR01 (SREF,NUMX,NUMY,NUREF,VBNNR,NUND,VBNNN)
      END IF
C
      END
