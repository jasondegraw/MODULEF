      SUBROUTINE LIRCAP (IMAT,NUMA,E,NU)
C
C***********************************************************************
C     BUT : LEGIR LAS CARACTERISTICAS FISICAS DE LOS MATERIALS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER*5     TEXTE(4),TXT
      LOGICAL         OC
      INTEGER         IMAT(NE),NUMA(*)
      REAL            E(*),NU(*)
      COMMON /CTFPAR/ CTFPA1(2),NE,CTFPA2(12)
      COMMON /CTFINT/ CTFIN1,NMAT,CTFIN2(9)
      COMMON /CTFAIO/ OC,CTFAI1(3),NUMERO
C
 1000 FORMAT (/'  *** MODULES D''YOUNG E COEFICIENTS DE POISSON :')
 1001 FORMAT (/'  *** MODULES D''YOUNG ET COEFFICIENTS DE POISSON :')
 1002 FORMAT (I5,A,' MATERIAL, NUMERO',I4,'  :')
 1003 FORMAT (I5,A,' MATERIAU, NUMERO',I4,'  :')
C
      IW = IINFO ('I')
      TEXTE(1) = '-IER '
      TEXTE(2) = '-IEME'
      IF (OC)  TEXTE(2) = '-EN  '
C
C - - IDENTIFICACION DE LOS MATERIALS
C
      NMAT = 0
      DO 2 I=1,NE
      IF (IMAT(I).GT.0)  THEN
         NMAT        = NMAT+1
         NUMA(NMAT)  = IMAT(I)
         IMAT(I)     = 0
         DO 1 J=I+1,NE
         IF (IMAT(J).EQ.NUMA(NMAT))  IMAT(J) = 0
    1    CONTINUE
      END IF
    2 CONTINUE
C
      DO 3 I=1,NMAT-1
      DO 3 J=1,NMAT-I
      L = J+1
      IF (NUMA(J).GT.NUMA(L))  THEN
         K       = NUMA(J)
         NUMA(J) = NUMA(L)
         NUMA(L) = K
      END IF
    3 CONTINUE
C
C - - LEGIR E E NU
C
      ASSIGN 1001 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      WRITE (IW,IFORM)
      IF (NMAT.EQ.1)  THEN
         NUMERO = 2
         CALL LEGREA (E(1))
         NUMERO = 3
         CALL LEGREA (NU(1))
      ELSE
         ASSIGN 1003 TO IFORM
         IF (OC)  ASSIGN 1002 TO IFORM
         TXT = TEXTE(1)
         DO 4 I=1,NMAT
         WRITE (IW,IFORM)  I,TXT,NUMA(I)
         NUMERO = 2
         CALL LEGREA (E(I))
         NUMERO = 3
         CALL LEGREA (NU(I))
    4    TXT = TEXTE(2)
      END IF
C
      END
