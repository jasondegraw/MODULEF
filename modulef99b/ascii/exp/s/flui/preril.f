      SUBROUTINE PRERIL(G,IUW,IFRO,NP,NP1,CSI,EFFE,NBAND,INDE)
C  **************************************************************
C              SUBROUTINE PRERIL
C
C  BUT: PREPARATION DES DONNEES POUR LE SOUSPROGRAM RELPRJ
C  ---  (MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DOUBLE PRECISION CSI,EFFE
      DIMENSION G(*),IUW(*),CSI(*),IFRO(*),EFFE(*),INDE(NP,*)
      NP1=0
      DO 3 I=1,NP
      IUW(I)=0
      IF(IFRO(I))1,1,3
    1 IF(ABS(G(I)-1.).GT.1.E-5) GO TO 3
      NVI=INDE(I,NBAND)
      DO 2 K=2,NVI
      J=INDE(I,K)
    2 IF(ABS(G(J)-1.).GT.1.E-5) GO TO 3
      NP1=NP1+1
      IUW(NP1)=I
      CSI(NP1)=-EFFE(I)
    3 CONTINUE
      END
