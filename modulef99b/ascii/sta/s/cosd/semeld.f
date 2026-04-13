      SUBROUTINE SEMELD(NFTAE,NFNDL1,NOEUD,NONEU,BER,BBB,BB,NDSM,M,ND,
     +           NP1)
C **********************************************************************
C CALCUL DE L'APPORT DU SECOND MEMBRE ELEMENTAIRE DANS LE VECTEUR ERREUR
      DOUBLE PRECISION BER,BBB,BB
      DIMENSION M(*),BER(NDSM,*),BBB(NDSM,*),BB(*),NONEU(*)
      READ(NFTAE) LE,NDC,NN,((BBB(I,J),I=1,NDC),J=1,NN)
      N=0
      DO 1 I=1,NOEUD
         I1=NDL(NONEU(I))+1
         I2=NDL(NONEU(I)+1)
         DO 1 J=I1,I2
         DO 1 K=1,NDSM
            N=N+1
            BER(K,J)=BER(K,J)-BB(N)
    1 CONTINUE
      IF(N.NE.(NDSM*NN)) STOP 111
      END
