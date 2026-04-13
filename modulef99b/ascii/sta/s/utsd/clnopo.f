      SUBROUTINE CLNOPO (M,XM,IANOP2,IANOP4,IA,NCGE,NDSDE,NNO,NONO,
     +                   NPO,NOPOI,COORP,NREF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  LIRE LE TABLEAU NOP5  ET LE METTRE EN CLAIR (!)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,XM    : LE SUPER TABLEAU
C  IA      : ADRESSE DU DEBUT DU TABLEAU NOP5  ( IANOP5 )
C  OUT :
C  ---
C  MEMES MNEMONIQUES QUE DANS LA BROCHURE < DESCRIPTION DES S.D. >
C  IA      : ACTUALISE ( DEBUT DE L'ELEMENT SUIVANT )
C  COORP   : COORDONNEES DES POINTS
C  NREF    : TABLEAU DES NUMEROS DE REFERENCE
C              3-D : POINTS,ARETES,FACES
C              2-D : POINTS,ARETES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  F. HECHT   .  INRIA   . JUIN 1982
C  ...................................................................
      DIMENSION M(*),XM(*),NONO(*),NOPOI(*),COORP(*),NREF(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/,' %% ERREUR CLNOPO :',/,
     +       ' INCOMPATIBILITE ENTRE LES NUMEROS DE ',
     +       'REFERENCES ET LE TYPE DE L ELEMENT',/,' INING =',I6,/,
     +       ' NCGE =',I6)
C
      NDIM   = M(IANOP2)
      NCOPNP = M(IANOP2+3)
      IA4    = IANOP4-1-NDIM
      NCGE   = M(IA)
      IA = IA+1
      NMAE   = M(IA)
      IA = IA+1
      NDSDE  = M(IA)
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
      NBRE = NBSOME(NCGE) + NBFACE(NCGE) + NBARET(NCGE)
      DO 7 I=1,NBRE
         NREF(I) = 0
    7 CONTINUE
      IA = IA+1
      IF (NMAE .EQ .0) RETURN
      INING = M(IA)
      IF (NCGE .GT. 9) GO TO 20
      KS = NBSOME(NCGE)
      KA = KS+NBARET(NCGE)
      KF = NBSOME(NCGE) + NBFACE(NCGE) + NBARET(NCGE)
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
   20 WRITE (IMPRIM,100) INING,NCGE
      STOP
      END
