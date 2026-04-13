      SUBROUTINE AMATA(AE,A,IND,IAFF,NBAND,NP)
C  ****************************************************
C              SUBROUTINE AMATA
C
C  BUT: CONSTRUCTION DE LA MATRICE A
C  ---  POUR LE MODULE DAMIAN
C  ****************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  ****************************************************
      DOUBLE PRECISION AE,A
      DIMENSION A(NP,*),IND(NP,*),IAFF(*),AE(3,*)
      DO 1 K1=1,3
      I=IAFF(K1)
      DO 2 K2=1,3
      J=IAFF(K2)
      IF(J.NE.I) GO TO 3
      A(I,1)=A(I,1)+AE(K1,K2)
      GO TO 2
    3 CONTINUE
      DO 4 L=2,NBAND
      K=IND(I,L)
      IF(K.NE.0) GO TO 6
      IND(I,L)=J
    5 A(I,L)=A(I,L)+AE(K1,K2)
      GO TO 2
    6 IF(K.EQ.J) GO TO 5
    4 CONTINUE
    2 CONTINUE
    1 CONTINUE
      END
