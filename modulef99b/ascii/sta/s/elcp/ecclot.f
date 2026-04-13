      SUBROUTINE ECCLOT(M,DM,NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +X,Y,SURFAC,LSURFA,LCPT,NSIGMA,SIGMA,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTS AU BARYCENTRE
C  ---   DE CHAQUE TRIANGLE POUR L'ELEMENT DE PLAQUE TRIACLOT
C        (ELEMENT DE CLOUGH-TOCHER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SURFAC : SURFAC(1)=YOUNG ; SURFAC(2)=POISSON ; SURFAC(3)=EPAISSEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: D.MARINI,LAN-CNR, PAVIA ET IRIA,JANVIER 1980
C  ...................................................................
      CHARACTER*4 CHAR4
      DOUBLE PRECISION SURFAC,DSIGMA,DM,A11,A12,A21,A22,
     +A13,A23,DETER,SLN,E,T,ENU,ENU1,D,BX,BY,BXY,X1,Y1,B,
     +DX,DY,DXY,XD1,YD1,XD2,YD2,XD3,YD3
      DIMENSION X(*),Y(*),SURFAC(*),M(*),DM(*),NSIGMA(10),
     +SIGMA(2),DSIGMA(36),X1(3),Y1(3),BX(3),BY(3),BXY(3)
     +,B(3,12)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A13,A21,A22,A23,
     +DETER,SLN(30,12),N(286)
      DATA IASOL,IAVALX,IAVALY,IAXNOD,IAYNOD,IAPESI/1,361,
     +372,383,404,425/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST= 12 + 36*NBREMO
      NSTOC=-1
      IF(NOCAL-1)1,1,2
    1 NINDI=1
      LSURFA=3*NBREMO
      RETURN
    2 IF(I2)3,3,4
    3 IF(LCPT-1)5,5,6
    5 IAD=0
      NOMD=ICHAR4(':DDD')
      LD=890
      CALL READRE(NTYTA,CHAR4(NOMD),IAD,LD,M,N)
      KK=(IAD-1)/NBREMO
      CALL TACLO(DM(KK+IASOL),DM(KK+IAVALX),DM(KK+IAVALY),
     +DM(KK+IAXNOD),DM(KK+IAYNOD),DM(KK+IAPESI))
    6 CONTINUE
      NOMD=ICHAR4(':DDD')
      CALL TROUVE(NTYT,CHAR4(NOMD),IAD,LD,N,M)
      KK=(IAD-1)/2
      A11=DBLE(X(2))-DBLE(X(1))
      A12=DBLE(X(3))-DBLE(X(1))
      A21=DBLE(Y(2))-DBLE(Y(1))
      A22=DBLE(Y(3))-DBLE(Y(1))
      DETER=A11*A22-A21*A12
      A13=DBLE(X(1))
      A23=DBLE(Y(1))
      CALL ELK(X,Y,DM(KK+IASOL),DM(KK+IAVALX),DM(KK+IAVALY))
      I2=1
    4 ENU=SURFAC(2)
      E=SURFAC(1)
      T=SURFAC(3)
      D=E*T*T*T/(12.*(1.-ENU*ENU))
      ENU1=1.-ENU
      NSIGMA(1)=1
      NSIGMA(2)=10
      NSIGMA(3)=12
      NSIGMA(4)=2
      NSIGMA(5)=2
      NSIGMA(6)=1
      NSIGMA(7)=NTYTA
      NSIGMA(8)=3
      NSIGMA(9)=12
      NSIGMA(10)=0
      XX=(X(1)+X(2)+X(3))/3.
      YY=(Y(1)+Y(2)+Y(3))/3.
      SIGMA(1)=XX
      SIGMA(2)=YY
      XD1=DBLE(XX)
      XD2=DBLE(X(2))
      XD3=DBLE(X(3))
      YD1=DBLE(YY)
      YD2=DBLE(Y(2))
      YD3=DBLE(Y(3))
      X1(1)=(XD1+XD2+XD3)/3.
      Y1(1)=(YD1+YD2+YD3)/3.
      X1(2)=(A13+XD1+XD3)/3.
      Y1(2)=(A23+YD1+YD3)/3.
      X1(3)=(A13+XD2+XD1)/3.
      Y1(3)=(A23+YD2+YD1)/3.
      DO 8 J=1,12
      KX=4
      KY=6
      KXY=5
      DO 7 K=1,3
      BX(K)=2.*SLN(KX,J)+6.*SLN(KX+3,J)*X1(K)+
     +2.*SLN(KX+5,J)*Y1(K)
      BY(K)=2.*SLN(KY,J)+6.*SLN(KY+2,J)*Y1(K)+
     +2.*SLN(KY+4,J)*X1(K)
      BXY(K)=SLN(KXY,J)+2.*SLN(KXY+4,J)*X1(K)+
     +2.*SLN(KXY+5,J)*Y1(K)
      KX=KX+10
      KY=KY+10
      KXY=KXY+10
    7 CONTINUE
      DX=(BX(1)+BX(2)+BX(3))/3.
      DY=(BY(1)+BY(2)+BY(3))/3.
      DXY=(BXY(1)+BXY(2)+BXY(3))/3.
      B(1,J)=-D*(DX+ENU*DY)
      B(2,J)=-D*(ENU*DX+DY)
      B(3,J)=D*ENU1*DXY
    8 CONTINUE
      K=1
      DO 9 J=1,3
      DSIGMA(K)=B(1,J+8)
      DSIGMA(K+1)=B(2,J+8)
      DSIGMA(K+2)=B(3,J+8)
      DSIGMA(9+K)=B(1,J+4)
      DSIGMA(10+K)=B(2,J+4)
      DSIGMA(11+K)=B(3,J+4)
      DSIGMA(18+K)=B(1,J)
      DSIGMA(19+K)=B(2,J)
      DSIGMA(20+K)=B(3,J)
      K=K+3
    9 CONTINUE
      DO 10 I=1,3
      DSIGMA(27+I)=B(I,8)
      DSIGMA(30+I)=B(I,4)
      DSIGMA(33+I)=B(I,12)
   10 CONTINUE
      END
