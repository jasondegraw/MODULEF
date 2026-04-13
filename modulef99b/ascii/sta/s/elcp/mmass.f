      SUBROUTINE MMASS(AE,XV,YV)
      DOUBLE PRECISION AE(*),A11,A12,A21,A22,DETER,P(21,9),XQ(21),
     +                 YQ(21),X(21),Y(21),W(21),XK(7),YK(7),ALFA1,
     +                 ALFA2,BETA1,BETA2,W1,W2,W3
      DIMENSION XV(*),YV(*)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A21,A22,DETER,SOL(30,9),
     +              NN(740)
      ALFA1=0.0597158717D0
      BETA1=0.4701420641D0
      ALFA2=0.7974269853D0
      BETA2=0.1012865073D0
      W1=0.225D0
      W2=0.1323941527D0
      W3=0.1259391805D0
      XK(1)=1./3.
      YK(1)=1./3.
      XK(2)=BETA1
      YK(2)=BETA1
      XK(3)=ALFA1
      YK(3)=BETA1
      XK(4)=BETA1
      YK(4)=ALFA1
      XK(5)=BETA2
      YK(5)=BETA2
      XK(6)=ALFA2
      YK(6)=BETA2
      XK(7)=BETA2
      YK(7)=ALFA2
      NPI=21
      NPT=7
      NPT2=2*NPT
      DO 1 I=1,NPT
      XKI=XK(I)
      YKI=YK(I)
      XQ(I)=(2.*XKI-YKI+1.)/3.
      YQ(I)=(2.*YKI-XKI+1.)/3.
      XQ(I+NPT)=XKI/3.
      YQ(I+NPT)=YKI+XKI/3.
      XQ(I+NPT2)=XKI+YKI/3.
      YQ(I+NPT2)=YKI/3.
    1 CONTINUE
      DO 2 L=1,NPI
      XQL=XQ(L)
      YQL=YQ(L)
      X(L)=A11*XQL+A12*YQL+XV(1)
      Y(L)=A21*XQL+A22*YQL+YV(1)
    2 CONTINUE
      K=1
      DO 3 LL=1,3
      W(K)=W1/6.
      W(K+1)=W2/6.
      W(K+2)=W2/6.
      W(K+3)=W2/6.
      W(K+4)=W3/6.
      W(K+5)=W3/6.
      W(K+6)=W3/6.
      K=K+NPT
    3 CONTINUE
      DO 4 I=1,45
    4 AE(I)=0.D0
      IJ=0
      DO 9 J=1,9
      K=0
      NP0=1
      NPF=NPT
      DO 6 LL=1,3
      DO 5 L=NP0,NPF
      XL=X(L)
      YL=Y(L)
      XLL=XL*XL
      YLL=YL*YL
      P(L,J)=SOL(K+1,J)+SOL(K+2,J)*XL+SOL(K+3,J)*YL+
     +SOL(K+4,J)*XLL+SOL(K+5,J)*XL*YL+SOL(K+6,J)*YLL+
     +SOL(K+7,J)*XLL*XL+SOL(K+8,J)*YLL*YL+SOL(K+9,J)*
     +XLL*YL+SOL(K+10,J)*XL*YLL
    5 CONTINUE
      K=K+10
      NP0=NP0+NPT
      NPF=NPF+NPT
    6 CONTINUE
      DO 8 I=1,J
      IJ=IJ+1
      DO 7 L=1,NPI
    7 AE(IJ)=AE(IJ)+P(L,I)*P(L,J)*W(L)
    8 CONTINUE
    9 CONTINUE
      END
