      SUBROUTINE PUNFIJ(NP,IFRO,W,U0,U,G,IND,A,E,INDE,NBAND,NP1,IW)
C  **************************************************************
C              SUBROUTINE PUNFIJ
C
C  BUT: APPLICATION DE L ALGORITHME DE 'JACOBI' POUR LA SOLUTION
C  ---  DU PROBLEME DE POINT-FIXE (MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DOUBLE PRECISION A,E
      DIMENSION IFRO(*),W(*),U0(*),U(*),G(*),IND(NP,*),
     +          A(NP,*),E(NP,*),INDE(NP,*),IW(*)
      NNP=NP
      DO 2 I=1,NP1
      J=IW(I)
      K=IFRO(J)
      W(J)=U0(J)+1.
      IF(K.EQ.2) GO TO 2
      CALL BIW(J,U,G,NBAND,IND,A,NNP,E,INDE,SUM)
      IF(K.NE.1) GO TO 1
      AMIN=W(J)
      IF(SUM.GT.AMIN) SUM=AMIN
    1 W(J)=SUM
    2 CONTINUE
      END
