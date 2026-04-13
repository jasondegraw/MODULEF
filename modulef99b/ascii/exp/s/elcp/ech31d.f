      SUBROUTINE ECH31D(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +X,Y,SURFAM,LSURFM,SURFAF,LSURFF,NDSM,NSIGMA,SIGMA,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTS AU BARYCENTRE
C  ---   DE CHAQUE TRIANGLE POUR L'ELEMENT DE PLAQUE ASHEH31D
C       (ASSUMED STRESSES HYBRID ELEMENT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SURFAM: SURFAM(1)=YOUNG ; SURFAM(2)=POISSON ; SURFAM(3)=EPAISSEUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR:D.MARINI, LAN-CNR, PAVIA ET IRIA JANVIER 1980
C ....................................................................
      DOUBLE PRECISION SURFAM,DSIGMA,A11,A12,A21,A22,DET,
     +B,B1,A,F,E,D,ENU,T,AA,COF,FAUS,C1,C2,A1,A2,A3,C3,
     +C,X1,Y1,DL1,TX1,TY1,XN1,YN1,DL2,TX2,TY2,
     +XN2,YN2,DL3,TX3,TY3,XN3,YN3,SURFAF,EFFE
      DIMENSION X(*),Y(*),SURFAM(*),NSIGMA( *),SIGMA(*),DSIGMA(*),
     +FAUS(9),B1(3,9),SURFAF(*)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A21,A22,DET,
     +DL1,TX1,TY1,XN1,YN1,DL2,TX2,TY2,XN2,YN2,DL3,
     +TX3,TY3,XN3,YN3,C(3,2),B(9,9),A(45),F(9),N(698)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=12 + 27*NBREMO + 3*NBREMO*NDSM
      NSTOC=-1
      IF(NOCAL-1)1,1,2
    1 NINDI=1
      LSURFM=3*NBREMO
      LSURFF=NBREMO*NDSM
      RETURN
    2 IF(I2)3,3,4
    3 A11=DBLE(X(2))-DBLE(X(1))
      A21=DBLE(Y(2))-DBLE(Y(1))
      A12=DBLE(X(3))-DBLE(X(1))
      A22=DBLE(Y(3))-DBLE(Y(1))
      DET=A11*A22-A21*A12
      C(1,1)=-A21/DET
      C(1,2)=A11/DET
      C(2,1)=-(A22-A21)/DET
      C(2,2)=-(A11-A12)/DET
      C(3,1)=A22/DET
      C(3,2)=-A12/DET
      DL1=DSQRT(A11*A11+A21*A21)
      TX1=A11/DL1
      TY1=A21/DL1
      XN1=TY1
      YN1=-TX1
      XX=X(3)-X(2)
      YY=Y(3)-Y(2)
      X1=DBLE(XX)
      Y1=DBLE(YY)
      DL2=DSQRT(X1*X1+Y1*Y1)
      TX2=X1/DL2
      TY2=Y1/DL2
      XN2=TY2
      YN2=-TX2
      DL3=DSQRT(A12*A12+A22*A22)
      TX3=-A12/DL3
      TY3=-A22/DL3
      XN3=TY3
      YN3=-TX3
      CALL EFVI(A11,A12,A21,A22,F)
      ENU=SURFAM(2)
      CALL AMAT(A,ENU)
      I2=1
    4 E=SURFAM(1)
      ENU=SURFAM(2)
      T=SURFAM(3)
      D=E*T*T*T/(12.*(1.-ENU*ENU))
      CALL BMAT(ENU)
      CALL BTA(B,A)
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
C     CALCOLO DI -INVERSA(A)*(F,V)
      COF=-2./D
      DO 19 I=1,9
      K=I*(I-1)/2
      AA=0.
      DO 16 J=1,I
   16 AA=AA+A(K+J)*F(J)
      J1=I+1
      IF(J1-9)17,17,19
   17 DO 18 J=J1,9
      KK=J*(J-1)/2+I
   18 AA=AA+A(KK)*F(J)
   19 FAUS(I)=AA*COF
C     PRODOTTO D*LAMDA*FAUS
      A1=-D/3.
      A2=A1*ENU
      A3=A2-A1
      C2=FAUS(1)+FAUS(2)+FAUS(3)
      C3=FAUS(7)+FAUS(8)+FAUS(9)
      C1=A1*C2+A2*C3
      C2=A2*C2+A1*C3
      C3=A3*(FAUS(4)+FAUS(5)+FAUS(6))
C      PRODOTTO D*LAMDA*A-1*BT
      DO 20 J=1,9
      AA=B(1,J)+B(2,J)+B(3,J)
      COF=B(7,J)+B(8,J)+B(9,J)
      B1(1,J)=A1*AA+A2*COF
      B1(2,J)=A2*AA+A1*COF
   20 B1(3,J)=A3*(B(4,J)+B(5,J)+B(6,J))
      K=0
      COF=2./DET
      DO 22 J=1,9
      DO 21 I=1,3
      K=K+1
   21 DSIGMA(K)=B1(I,J)*COF
   22 CONTINUE
C    VALORE DI F NEL BARICENTRO
      EFFE=0.5*(DBLE(XX)-DBLE(X(1)))*
     +(DBLE(YY)-DBLE(Y(1)))
  151 C3=C3+EFFE
      K=28
      DO 23 J=1,NDSM
      A1=SURFAF(J)
      DSIGMA(K)=C1*A1
      DSIGMA(K+NDSM)=C2*A1
      DSIGMA(K+2*NDSM)=C3*A1
      K=K+1
   23 CONTINUE
      END
