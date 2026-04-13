      SUBROUTINE MRIGID(AE,X,Y,ENU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE RIGIDITE (CLOUGH-TOCHER REDUIT)
C  PARAMETRES D'ENTREE
C        X,Y - COORDONNEES DES POINTS DE L' ELEMENT
C        ENU - COEFFICIENT DE POISSON
C  PARAMETRE RESULTAT
C        AE  - MATRICE DE RIGIDITE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR - ** C. CHINOSI ** - ISTITUTO DI MATEMATICA
C                                   PAVIA - OCTOBRE 1982
C ....................................................................
      DOUBLE PRECISION AE,ENU
      DIMENSION X(*),Y(*),X1(3),Y1(3),X2(3),Y2(3),X3(3),Y3(3)
     +,P1X(3,9),P2X(3,9),P3X(3,9),P1XY(3,9),P2XY(3,9),P3XY(3,9)
     +,P1Y(3,9),P2Y(3,9),P3Y(3,9),S(30),AE(*)
      COMMON/THELA0/NN(14),SOL(30,9),NNN(740)
      XB=(X(1)+X(2)+X(3))/3.
      YB=(Y(1)+Y(2)+Y(3))/3.
      X1(1)=(XB+X(2))/2.
      Y1(1)=(YB+Y(2))/2.
      X1(2)=(X(3)+X(2))/2.
      Y1(2)=(Y(3)+Y(2))/2.
      X1(3)=(XB+X(3))/2.
      Y1(3)=(YB+Y(3))/2.
      X2(1)=X1(3)
      Y2(1)=Y1(3)
      X2(2)=(X(3)+X(1))/2.
      Y2(2)=(Y(3)+Y(1))/2.
      X2(3)=(XB+X(1))/2.
      Y2(3)=(YB+Y(1))/2.
      X3(1)=X2(3)
      Y3(1)=Y2(3)
      X3(2)=(X(1)+X(2))/2.
      Y3(2)=(Y(1)+Y(2))/2.
      X3(3)=X1(1)
      Y3(3)=Y1(1)
      IJ=0
      DO 5 J=1,9
      DO 1 K=1,30
    1 S(K)=SOL(K,J)
      DO 2 L=1,3
      P1X(L,J)=2.*S(4)+6.*S(7)*X1(L)+2.*S(9)*Y1(L)
      P2X(L,J)=2.*S(14)+6.*S(17)*X2(L)+2.*S(19)*Y2(L)
      P3X(L,J)=2.*S(24)+6.*S(27)*X3(L)+2.*S(29)*Y3(L)
      P1XY(L,J)=S(5)+2.*S(9)*X1(L)+2.*S(10)*Y1(L)
      P2XY(L,J)=S(15)+2.*S(19)*X2(L)+2.*S(20)*Y2(L)
      P3XY(L,J)=S(25)+2.*S(29)*X3(L)+2.*S(30)*Y3(L)
      P1Y(L,J)=2.*S(6)+2.*S(10)*X1(L)+6.*S(8)*Y1(L)
      P2Y(L,J)=2.*S(16)+2.*S(20)*X2(L)+6.*S(18)*Y2(L)
    2 P3Y(L,J)=2.*S(26)+2.*S(30)*X3(L)+6.*S(28)*Y3(L)
      DO 4 I=1,J
      IJ=IJ+1
      AE(IJ)=0.D0
      DO 3 L=1,3
      A1=P1X(L,I)*P1X(L,J)+P2X(L,I)*P2X(L,J)+P3X(L,I)*P3X(L,J)
      A2=P1XY(L,I)*P1XY(L,J)+P2XY(L,I)*P2XY(L,J)+P3XY(L,I)*P3XY(L,J)
      A3=P1Y(L,I)*P1Y(L,J)+P2Y(L,I)*P2Y(L,J)+P3Y(L,I)*P3Y(L,J)
      A4=P1X(L,I)*P1Y(L,J)+P2X(L,I)*P2Y(L,J)+P3X(L,I)*P3Y(L,J)
      A5=P1X(L,J)*P1Y(L,I)+P2X(L,J)*P2Y(L,I)+P3X(L,J)*P3Y(L,I)
      AE(IJ)=AE(IJ)+A1+A3+2.*(1.-ENU)*A2+ENU*(A4+A5)
    3 CONTINUE
    4 CONTINUE
    5 CONTINUE
      END
