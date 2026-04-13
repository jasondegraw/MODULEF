      SUBROUTINE CLNO5C(NDIM,NCOPNP,NOP5,IA,NCGE,NDSDE,NNO,NONO,
     +                  NPO,NOPOI,COOR4,COORP)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : LIRE NOP5 ET COOR4 ( ALIAS NOP4 )  POUR REMPLIR NONO,NOPOI,...
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :  PL.GEORGE INRIA 1986
C ....................................................................
      DIMENSION NOP5(*),COOR4(*),NONO(*),NOPOI(*),COORP(*)
  100 FORMAT(/,' %% ERREUR CLNO5C :'/
     +       ' INCOMPATIBILITE ENTRE LES NUMEROS DE ',
     +       'REFERENCES ET LE TYPE DE L ELEMENT',/,' INING =',I6,/,
     +       ' NCGE =',I6)
C
      NCGE   = NOP5(IA)
      IA = IA+1
      NMAE   = NOP5(IA)
      IA = IA+1
      NDSDE  = NOP5(IA)
      IA = IA+1
      NNO    = NOP5(IA)
      DO 1 I=1,NNO
         IA = IA+1
         NONO(I) = NOP5(IA)
    1 CONTINUE
      IF (NCOPNP .EQ. 1) GOTO 3
      IA = IA+1
      NPO    = NOP5(IA)
      DO 2 I=1,NPO
         IA = IA+1
         NOPOI(I) = NOP5(IA)
    2 CONTINUE
      GOTO 5
    3 NPO    = NNO
      DO 4 I=1,NPO
         NOPOI(I) = NONO(I)
    4 CONTINUE
    5 IB = 0
      DO 6 I=1,NPO
         NP = ( NOPOI(I)-1 ) * NDIM
         DO 6 J=1,NDIM
            IB = IB+1
            COORP(IB) = COOR4(NP+J)
    6 CONTINUE
      IA = IA+1
      IF (NMAE .EQ .0) RETURN
      INING = NOP5(IA)
      KS = NBSOME(NCGE)
      KA = KS+NBARET(NCGE)
      KF = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
      GOTO (8,10,12),INING
    8 K1 = KA+1
      IF(K1 .GT. KF) GOTO 20
      IA = IA + KF - K1 + 1
   10 K1 = KS+1
      IF(K1 .GT. KA) GOTO 20
      IA = IA + KA - K1 + 1
   12 K1 = 1
      IF(K1 .GT. KS) GOTO 20
      IA = IA + KS
      IA = IA+1
      RETURN
   20 IMPRIM = IINFO('I')
      WRITE (IMPRIM,100) INING,NCGE
      STOP
      END
