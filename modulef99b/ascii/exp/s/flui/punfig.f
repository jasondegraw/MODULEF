      SUBROUTINE PUNFIG(NP,IFRO,U0,U,G,IND,A,E,INDE,NBAND,NP1,IW)
C  **************************************************************
C              SUBROUTINE PUNFIG
C
C  BUT: APPLICATION DE L ALGORITHME DE 'GAUSS-SEIDEL' POUR LA
C  ---  SOLUTION DU PROBLEME DE POINT-FIXE (MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DOUBLE PRECISION A,E
      DIMENSION IFRO(*),U0(*),U(*),G(*),IND(NP,*),
     +          A(NP,*),E(NP,*),INDE(NP,*),IW(*)
      NNP=NP
      DO 2 I=1,NP1
      J=IW(I)
      K=IFRO(J)
      U(J)=U0(J)
      G(J)=1.
      IF(K.EQ.2) GO TO 2
      CALL BIW(J,U,G,NBAND,IND,A,NNP,E,INDE,SUM)
      IF(K.NE.1) GO TO 1
      AMIN=U0(J)+1.
      IF(SUM.GT.AMIN) GO TO 2
    1 CONTINUE
      AMIN=SUM
      AMAX=0.
      IF(AMIN.LE.1.) GO TO 3
      AMAX=AMIN-1.
      AMIN=1.
    3 U(J)=AMAX
      G(J)=AMIN
    2 CONTINUE
      END
