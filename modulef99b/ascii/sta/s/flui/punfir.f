      SUBROUTINE PUNFIR(NP,IFRO,U0,U,G,IND,A,E,INDE,NBAND,H,NP1,IW,
     +                  OMEGA)
C  **************************************************************
C              SUBROUTINE PUNFIR
C
C  BUT: APPLICATION DE L ALGORITHME DE 'GAUSS-SEIDEL+RELAXATION'
C  ---  POUR LA SOLUTION DU PROBLEME DE POINT-FIXE (MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DOUBLE PRECISION A,E
      DIMENSION IFRO(*),U0(*),G(*),U(*),IND(NP,*),
     +          A(NP,*),E(NP,*),INDE(NP,*),IW(*)
      NNP=NP
      OMEGA1=1.-OMEGA
      HH=1.+H
      DO 5 I=1,NP1
      J=IW(I)
      K=IFRO(J)
      AUS=U(J)
      U(J)=U0(J)
      G(J)=1.
      IF(K.EQ.2) GO TO 5
      CALL BIW(J,U,G,NBAND,IND,A,NNP,E,INDE,SUM)
      IF(K.NE.1) GO TO 1
      AMIN=U0(J)+1.
      IF(SUM.GT.AMIN) GO TO 5
      GO TO 3
    1 IF(SUM.LE.HH) GO TO 3
      U(J)=OMEGA1*AUS+OMEGA*(SUM-1.)
      IF(U(J).LE.1.E-6) U(J)=0.
      G(J)=1.
      GO TO 5
    3 AMAX=0.
      IF(SUM.LE.1.) GO TO 4
      AMAX=SUM-1.
      SUM=1.
    4 U(J)=AMAX
      G(J)=SUM
    5 CONTINUE
      END
