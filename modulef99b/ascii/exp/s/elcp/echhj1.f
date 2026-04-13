      SUBROUTINE ECHHJ1(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +X,Y,SURFAM,LSURFM,NSIGMA,SIGMA,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTS AU BARYCENTRE
C  ---   DE CHAQUE TRIANGLE POUR L'ELEMENT DE PLAQUE MIXTHHJ1
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SURFAM: SURFAM(1)=YOUNG  ; SURFAM(2)=POISSON ; SURFAM(3)=EPAISSEUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR:D.MARINI, LAN-CNR, PAVIA ET IRIA JANVIER 1980
C ....................................................................
      DOUBLE PRECISION SURFAM,DSIGMA,A11,A12,A21,A22,DET,
     +B,B1,A,E,D,ENU,T,AA,COF,C1,C2,A1,A2,A3,C3,
     +C,X1,Y1,DL1,TX1,TY1,XN1,YN1,DL2,TX2,TY2,
     +XN2,YN2,DL3,TX3,TY3,XN3,YN3
      DIMENSION X(*),Y(*),SURFAM(*),NSIGMA( *),SIGMA(*),DSIGMA(*),
     +B1(3,9)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A21,A22,DET,
     +DL1,TX1,TY1,XN1,YN1,DL2,TX2,TY2,XN2,YN2,DL3,
     +TX3,TY3,XN3,YN3,IS1,IS2,IS3,IS4,B(3,6),A(3,3),N(922)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 12 + 18*NBREMO
      NSTOC=-1
      IF(NOCAL-1)1,1,2
    1 NINDI=1
      LSURFM=3*NBREMO
      RETURN
    2 IF(I2)3,3,4
    3 A11=DBLE(X(2))-DBLE(X(1))
      A21=DBLE(Y(2))-DBLE(Y(1))
      A12=DBLE(X(3))-DBLE(X(1))
      A22=DBLE(Y(3))-DBLE(Y(1))
      DET=A11*A22-A21*A12
      DL1=DSQRT(A11*A11+A21*A21)
      TX1=A11/DL1
      TY1=A21/DL1
      XN1=TY1
      YN1=-TX1
      XX=X(2)-X(1)
      YY=Y(2)-Y(1)
      ZZ=0.
      IS1=ISIGNO(XX,YY,ZZ)
      XX=X(3)-X(2)
      YY=Y(3)-Y(2)
      X1=DBLE(XX)
      Y1=DBLE(YY)
      DL2=DSQRT(X1*X1+Y1*Y1)
      TX2=X1/DL2
      TY2=Y1/DL2
      XN2=TY2
      YN2=-TX2
      IS2=ISIGNO(XX,YY,ZZ)
      DL3=DSQRT(A12*A12+A22*A22)
      TX3=-A12/DL3
      TY3=-A22/DL3
      XN3=TY3
      YN3=-TX3
      XX=X(1)-X(3)
      YY=Y(1)-Y(3)
      IS3=ISIGNO(XX,YY,ZZ)
      ENU=SURFAM(2)
      CALL MAMIXT(A,ENU)
C      E=SURFAM(1)
C      T=SURFAM(3)
      CALL MBMIXT(ENU)
      I2=1
    4 E=SURFAM(1)
      ENU=SURFAM(2)
      T=SURFAM(3)
      D=E*T*T*T/(12.*(1.-ENU*ENU))
      CALL ABD(B,A,D,DET)
      NSIGMA(1)=1
      NSIGMA(2)=10
      NSIGMA(3)=12
      NSIGMA(4)=2
      NSIGMA(5)=2
      NSIGMA(6)=1
      NSIGMA(7)=NTYTA
      NSIGMA(8)=3
      NSIGMA(9)=6
      NSIGMA(10)=0
      XX=(X(1)+X(2)+X(3))/3.
      YY=(Y(1)+Y(2)+Y(3))/3.
      SIGMA(1)=XX
      SIGMA(2)=YY
      A1=-D
      A2=A1*ENU
      A3=A2-A1
C      PRODOTTO D*LAMDA*A-1*BT
      DO 20 J=1,6
      B1(1,J)=A1*B(1,J)+A2*B(3,J)
      B1(2,J)=A2*B(1,J)+A1*B(3,J)
      B1(3,J)=A3*B(2,J)
   20 CONTINUE
      K=0
      DO 22 J=1,6
      DO 21 I=1,3
      K=K+1
   21 DSIGMA(K)=B1(I,J)
   22 CONTINUE
      END
