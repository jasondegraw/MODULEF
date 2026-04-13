      SUBROUTINE BIW(I,U,GAMMA,NBAND,IND,A,NOE,E,INDE,SUM)
C  *********************************************************
C              SUBROUTINE BIW
C
C  BUT: APPLICATION DE L OPERATEUR DE POINT-FIXE
C  ---  POUR LE MODULE DAMIAN
C  *********************************************************
C  PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                IAN-CNR, PAVIA  DECEMBRE 1983
C  *********************************************************
      DOUBLE PRECISION A,E,A11,E11
      DIMENSION U(*),GAMMA(*),IND(NOE,*),A(NOE,*),E(NOE,*),
     +INDE(NOE,*)
      SUM=0.
      DO 1 L=2,NBAND
      J=IND(I,L)
      IF(J.EQ.0) GO TO 2
    1 SUM=SUM+A(I,L)*U(J)
    2 CONTINUE
      DO 3 L=2,NBAND
      J=INDE(I,L)
      IF(J.EQ.0) GO TO 4
    3 SUM=SUM+E(I,L)*GAMMA(J)
    4 SUM=-SUM
      E11=E(I,1)
      A11=A(I,1)
      SUM1=SUM
      SUM=1.+(SUM-E11)/A11
      IF(SUM1.GE.E11) RETURN
      SUM=SUM1/E11
      END
