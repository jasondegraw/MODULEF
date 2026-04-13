      SUBROUTINE VENDXY (NUMREF,NUMX,NUMY,NUREF,VBNNR)
C
C***********************************************************************
C     BUT : INTERPRETATION DES DONNEES DECRIVANT LES CONDITIONS AUX
C           LIMITES POUR DES DEPLACEMENTS NON NULS IMPOSES SUR DES
C           NOEUDS ISOLES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1990                :
C-----------------------------------------------------------------------
C
      LOGICAL         OC
      INTEGER         NUREF(*),NUMX(*),NUMY(*)
      REAL            VBNNR(2,*)
      COMMON /CTFINT/ CTFIN1(9),NBCLRF,CTFIN2
      COMMON /CTFMMG/ CTFMM1(7),NBRFX,NBRFY,CTFMM2(2)
      COMMON /CTFAIO/ OC,CTFAI1(4)
C
 1000 FORMAT (33X,'DE DESPLACAMENT IMPAUSAT EN X',E15.5)
 1001 FORMAT (33X,'DE DEPLACEMENT   IMPOSE  EN X',E15.5)
 1002 FORMAT (33X,'DE DESPLACAMENT IMPAUSAT EN Y',E15.5)
 1003 FORMAT (33X,'DE DEPLACEMENT   IMPOSE  EN Y',E15.5)
C
      IW = IINFO ('I')
C
      ICODE = 0
      DO 1 IREF=1,NBCLRF
      IF (NUREF(IREF).EQ.NUMREF)  THEN
         ICODE = 1
         IF (VBNNR(1,IREF).LT.1.E15)  THEN
            ASSIGN 1001 TO IFORM
            IF (OC)  ASSIGN 1000 TO IFORM
            WRITE (IW,IFORM)  VBNNR(1,IREF)
         END IF
         IF (VBNNR(2,IREF).LT.1.E15)  THEN
            ASSIGN 1003 TO IFORM
            IF (OC)  ASSIGN 1002 TO IFORM
            WRITE (IW,IFORM)  VBNNR(2,IREF)
         END IF
         GOTO 2
      END IF
    1 CONTINUE
C
    2 IF (ICODE.EQ.0)  THEN
         ZERO  = 0.E0
         DO 3 IREF=1,NBRFX
         IF (NUMX(IREF).EQ.NUMREF)  THEN
            ASSIGN 1001 TO IFORM
            IF (OC)  ASSIGN 1000 TO IFORM
            WRITE (IW,IFORM)  ZERO
            GOTO 4
         END IF
    3    CONTINUE
C
    4   DO 5 IREF=1,NBRFY
         IF (NUMY(IREF).EQ.NUMREF)  THEN
            ASSIGN 1003 TO IFORM
            IF (OC)  ASSIGN 1002 TO IFORM
            WRITE (IW,IFORM)  ZERO
         END IF
    5   CONTINUE
      END IF
C
      END
