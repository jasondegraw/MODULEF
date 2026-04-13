      SUBROUTINE INITV(T11,T12,T21,T22,T31,T32,V)
      DOUBLE PRECISION T11,T12,T21,T22,T31,T32,V,TT1,TT2
      DIMENSION V(9,2,*)
      TT1=T11
      TT2=T12
      DO 1 I=1,3
      K1=3*(I-1)+1
      K2=K1+1
      K3=K1+2
      V(K1,1,1)=0.
      V(K1,1,2)=1.
      V(K1,2,1)=0.
      V(K1,2,2)=0.
      V(K2,1,1)=0.
      V(K2,1,2)=0.
      V(K2,2,1)=0.
      V(K2,2,2)=1.
      V(K3,1,1)=12*T12
      V(K3,1,2)=-6*T12
      V(K3,2,1)=-12*T11
      V(K3,2,2)=6*T11
      IF(I.NE.1) GOTO2
      T11=T21
      T12=T22
      GOTO1
    2 IF(I.NE.2) GOTO3
      T11=T31
      T12=T32
      GOTO1
    3 T11=TT1
      T12=TT2
    1 CONTINUE
      END
