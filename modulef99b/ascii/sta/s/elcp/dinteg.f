      SUBROUTINE  DINTEG(Q)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE Q(I,K,J,L)  INTEGRATION EXACTE SUR LE TRIANGLE UNITE
C        ELEMENT FINI TRIANGULAIRE DE PLAQUE DE CLASSE C0. ( 3 NOEUDS ).
C        3 DEGRES DE LIBERTE PAR NOEUDS :  W       FLECHE
C                                       :  DW/DY   ROTATION X
C                                       : -DW/DX   ROTATION Y
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  VERSION DU 03-03-1978     VAZEILLES     D.M.A.J.  10-06-1982
C  Q(9,3,9,3) REMPLACE PAR Q(9,3,27) : PATRICK LAUG INRIA 24/05/83
C ....................................................................
      DOUBLE PRECISION A,B,C,Q,S,T,U,V,X,Y,Z,DV
      DIMENSION        A(27),B(27),C(27),Q(9,3, *)
      DATA A/12.,8.,-6.,6.,3.,-4.,0.,1.,0.,-12.,-4.,6.,
     +0.,1.,0.,-6.,-3.,2.,0.,-4.,0.,0.,-1.,0.,0.,-1.,0./,
     +B/8.,12.,-6.,1.,0.,0.,3.,6.,-4.,-4.,0.,0.,-1.,0.,0.,
     +-1.,0.,0.,-4.,-12.,6.,-3.,-6.,2.,1.,0.,0./,
     +C/+8.,+8.,-4.,3.,1.,-1.5,1.,3.,-1.5,-4.,-4., 2.,
     +1.,-1.,0.5,-3.,-1.,0.5   ,-4.,-4.,2.,-1.,-3.,0.5,-1.,1.,0.5/
      DV(T,U,V,X,Y,Z)=(T*X+U*Y)/12.+(T*Y+X*U)/24.+((T+U)*Z+(X+Y)*V)/6.+
     +V*Z/2.
      DO 1 I=1,27,3
      IP=(I+2)/3
      I1=I+1
      I2=I1+1
      DO 2 J=I,27,3
      JP=(J+2)/3
      J1=J+1
      J2=J1+1
      S=DV(A(I),A(I1),A(I2),A(J),A(J1),A(J2))
      Q(IP,1,JP)=S
      Q(JP,1,IP)=S
      S=DV(B(I),B(I1),B(I2),B(J),B(J1),B(J2))
      Q(IP,2,JP+9)=S
      Q(JP,2,IP+9)=S
      S=DV(C(I),C(I1),C(I2),C(J),C(J1),C(J2))
      Q(IP,3,JP+18)=S
      Q(JP,3,IP+18)=S
    2 CONTINUE
      DO 3 M=1,27,3
      MP=(M+2)/3
      M1=M+1
      M2=M1+1
      S=DV(A(I),A(I1),A(I2),B(M),B(M1),B(M2))
      Q(IP,1,MP+9)=S
      Q(MP,2,IP)  =S
      S=DV(A(I),A(I1),A(I2),C(M),C(M1),C(M2))
      Q(IP,1,MP+18)=S
      Q(MP,3,IP)  =S
      S=DV(B(I),B(I1),B(I2),C(M),C(M1),C(M2))
      Q(IP,2,MP+18)=S
      Q(MP,3,IP+9) =S
    3 CONTINUE
    1 CONTINUE
      END
