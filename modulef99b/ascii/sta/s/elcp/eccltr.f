      SUBROUTINE ECCLTR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFAC,
     +                  LSURFA,NSIGMA,SIGMA,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES AU
C  ---   BARYCENTRE DE CHAQUE TRIANGLE POUR L'ELEMENT DE PLAQUE
C        TRIACLTR (ELEMENT DE CLOUGH-TOCHER REDUIT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SURFAC : SURFAC(1)=YOUNG ; SURFAC(2)=POISSON ; SURFAC(3)=EPAISSEUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: C.CHINOSI  -ISTITUTO DI MATEMATICA-PAVIA  OCTOBRE 1982
C ....................................................................
      DOUBLE PRECISION SURFAC,DSIGMA,A11,A12,A21,A22,DETER,E,T,ENU
     +,ENU1,D,DX,DY,DXY
      DIMENSION X(*),Y(*),SURFAC(*),NSIGMA(10),SIGMA(2),DSIGMA(27),
     +XB(3),YB(3),BX(3),BY(3),BXY(3)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A21,A22,DETER,SOL(30,9),
     +N(740)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST= 12+27*NBREMO
      NSTOC=-1
      IF(NOCAL-1)1,1,2
    1 NINDI=1
      LSURFA=3*NBREMO
      RETURN
    2 IF(I2)3,3,4
    3 A11=DBLE(X(2))-DBLE(X(1))
      A12=DBLE(X(3))-DBLE(X(1))
      A21=DBLE(Y(2))-DBLE(Y(1))
      A22=DBLE(Y(3))-DBLE(Y(1))
      DETER=A11*A22-A12*A21
      CALL FBASE(X,Y)
    4 ENU=SURFAC(2)
      E=SURFAC(1)
      T=SURFAC(3)
      D=E*T*T*T/(12.D0*(1.D0-ENU*ENU))
      ENU1=1.D0-ENU
      NSIGMA(1)=1
      NSIGMA(2)=10
      NSIGMA(3)=12
      NSIGMA(4)=2
      NSIGMA(5)=2
      NSIGMA(6)=1
      NSIGMA(7)=NTYTA
      NSIGMA(8)=3
      NSIGMA(9)=9
      NSIGMA(10)=0
      XX=(X(1)+X(2)+X(3))/3.
      YY=(Y(1)+Y(2)+Y(3))/3.
      SIGMA(1)=XX
      SIGMA(2)=YY
      XB(1)=(X(2)+X(3)+XX)/3.
      YB(1)=(Y(2)+Y(3)+YY)/3.
      XB(2)=(X(1)+X(3)+XX)/3.
      YB(2)=(Y(1)+Y(3)+YY)/3.
      XB(3)=(X(1)+X(2)+XX)/3.
      YB(3)=(Y(1)+Y(2)+YY)/3.
      KK=1
      DO 6 J=1,9
      KX=4
      KY=6
      KXY=5
      DO 5 K=1,3
      BX(K)=2.*SOL(KX,J)+6.*SOL(KX+3,J)*XB(K)+2.*SOL(KX+5,J)*YB(K)
      BY(K)=2.*SOL(KY,J)+2.*SOL(KY+4,J)*XB(K)+6.*SOL(KY+2,J)*YB(K)
      BXY(K)=SOL(KXY,J)+2.*SOL(KXY+4,J)*XB(K)+2.*SOL(KXY+5,J)*YB(K)
      KX=KX+10
      KY=KY+10
      KXY=KXY+10
    5 CONTINUE
      DX=(BX(1)+BX(2)+BX(3))/3.
      DY=(BY(1)+BY(2)+BY(3))/3.
      DXY=(BXY(1)+BXY(2)+BXY(3))/3.
      DSIGMA(KK)=-D*(DX+ENU*DY)
      DSIGMA(KK+1)=-D*(ENU*DX+DY)
      DSIGMA(KK+2)=D*ENU1*DXY
      KK=KK+3
    6 CONTINUE
      END
