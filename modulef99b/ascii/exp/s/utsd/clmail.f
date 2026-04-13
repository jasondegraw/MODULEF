      SUBROUTINE CLMAIL(M,XM,IA,NTYE,NDSDE,NNO,NONO,NPO,NOPOI,COORP,
     +                  NREF,NCGE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT   :  LIRE LE TABLEAU MAIL  ET LE METTRE EN CLAIR (!)
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,XM    : TABLEAU M
C  IA      : ADRESSE DU DEBUT DU TABLEAU MAIL  ( IAMAIL )
C  OUT :
C  ---
C  MEMES MNEMONIQUES QUE DANS LA BROCHURE < DESCRIPTION DES S.D. >
C  IA      : ACTUALISE ( DEBUT DE L ELEMENT SUIVANT )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS :  P.L. GEORGE  (F. HECHT)   .  INRIA   . JUIN 1982
C  ....................................................................
C  DATA DES NOMBRES DE SOMMETS,ARETES,FACES PAR TYPE D ELEMENT
      DIMENSION M(*),XM(*),NONO(*),NOPOI(*),COORP(*),NREF(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALMAIL/NEMAIL,NM0A1(6),NMAI2,IAMAI2,LMAI2,NM3AB(27),
     +                     NMAIC,IAMAIC,LMAIC,NMDAL(27)
      COMMON/ALCOOR/NECOOR,NCOO0,IACOO0,LCOO0,NCOO1,IACOO1,LCOO1,
     +                     NCOO2,IACOO2,LCOO2,NCOO3,IACOO3,LCOO3,
     +                     NCOO4,IACOO4,LCOO4
  100 FORMAT(' CAS NON TRAITE OU IMPOSSIBILITE DANS CLMAIL',/,
     +       ' NCARAC =',I9,/,' NCGE =',I9,' STOP.....',/,132('&'))
C
      NDIM   = M(IAMAI2)
      NCOPNP = M(IAMAI2+7)
      NCARAC = M(IAMAI2+6)
      IA4    = IACOO4-1-NDIM
      IA = IA+1
      NTYE   = M(IA)
      IA = IA+1
      NMAE   = M(IA)
      IA = IA+1
      NDSDE  = M(IA)
      IA = IA+1
      IF (NCARAC .NE. 0) GO TO 20
      IA = IA+1
      NNO    = M(IA)
      DO 1 I=1,NNO
         IA = IA+1
         NONO(I) = M(IA)
    1 CONTINUE
      IF (NCOPNP .EQ. 1) GOTO 3
      IA = IA+1
      NPO    = M(IA)
      DO 2 I=1,NPO
         IA = IA+1
         NOPOI(I) = M(IA)
    2 CONTINUE
      GOTO 5
    3 NPO    = NNO
      DO 4 I=1,NPO
         NOPOI(I) = NONO(I)
    4 CONTINUE
    5 IB = 0
      DO 6 I=1,NPO
         NP = NOPOI(I)*NDIM+IA4
         DO 6 J=1,NDIM
            IB = IB+1
            COORP(IB) = XM(NP+J)
    6 CONTINUE
      NCGE = M(IAMAIC +NTYE-1)
      NBRE = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
      DO 7 I=1,NBRE
         NREF(I) = 0
    7 CONTINUE
      IA = IA+1
      IF (NMAE .EQ .0) RETURN
      INING = M(IA)
      IF (NCGE .GT. 7) GO TO 20
      KS = NBSOME(NCGE)
      KA = KS+NBARET(NCGE)
      KF = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
      GOTO (8,10,12),INING
    8 K1 = KA+1
      IF(K1 .GT. KF) GOTO 20
      DO 9 I=K1,KF
         IA = IA+1
         NREF(I) = M(IA)
    9 CONTINUE
   10 K1 = KS+1
      IF(K1 .GT. KA) GOTO 20
      DO 11 I=K1,KA
         IA = IA+1
         NREF(I) = M(IA)
   11 CONTINUE
   12 K1 = 1
      IF(K1 .GT. KS) GOTO 20
      DO 13 I=1,KS
         IA = IA+1
         NREF(I) = M(IA)
   13 CONTINUE
      IA = IA+1
      RETURN
   20 WRITE (IMPRIM,100) NCARAC,NCGE
      STOP
      END
