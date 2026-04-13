      SUBROUTINE TACLO(SOL,VALX,VALY,XQ,YQ,W)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : THIS SUBROUTINE EVALUATES FOR THE CLOUGH-TOCHER ELEMENT
C            1. THE BASIS FUNCTIONS
C            2.THE FIRST DERIVATIVE OF THE BASIS FUNCTIONS
C            3. A GAUSSIAN QUADRATURE FORMULA ON THE REFERENCE ELEMENT
C  OUTPUT PARAMETERS
C        SOL - 30XNTOT DOUBLE PRECISION MATRIX CONTAINING THE
C        COEFFICIENTS OF THE BASIS FUNCTIONS ON THE REFERENCE ELEMENT
C        VALX-VALY - DOUBLE PRECISION WORKS VECTORS USED FOR THE
C        EVALUATION OF THE FIRST ORDER DERIVATIVES
C        XQ,YQ     - DOUBLE PRECISION VECTORS, OF LENGTH NPI,
C                    NPI=NUMBER OF INTEGRATING POINTS
C                    CONTAINING THE X AND Y COORDINATES OF THE
C                    INTEGRATING POINTS.
C        W         - DOUBLE PRECISION VECTOR ,OF LENGTH NPI, CONTAINING
C                    THE WEIGHTS OF THE QUADRATURE FORMULA
C
C  SUBROUTINES AND FUNCTION SUBPROGRAM REQUIRED : DLLSQ,PUNT,DERX,DERY
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -DECEMBER 1979
C ....................................................................
      DOUBLE PRECISION VALX,VALY,XQ,YQ,W
      DOUBLE PRECISION S,AA,R,AUS
      DOUBLE PRECISION XX,AUX
      DOUBLE PRECISION RR
      DOUBLE PRECISION SOL
      DOUBLE PRECISION A1,W1
      DOUBLE PRECISION D
      DIMENSION DX(18,12),DY(18,12)
      DIMENSION A(10,10,3),C1(10),C2(10),S(30,30),AA(900)
      DIMENSION SOL(30, *),VALX( *),VALY( *),XQ( *),YQ( *),W( *)
      DIMENSION X(10),Y(10)
      DIMENSION AUS(30,30)
      DIMENSION DEP(30)
      DIMENSION ALFA(7,3),W1(3)      ,PL(3,3),PLA(3,9),A1(5)
      DIMENSION XL(7,2)
      DIMENSION R(30)
      DIMENSION XX(30),AUX(60),IPIV(30)
      DIMENSION RR(900)
C
C     CALCOLO DELLE FUNZIONI DI BASE SUL TRIANGOLO DI RIFERIMENTO
C
      NTOT=12
      NN=30
      NNN=NN*NN
      X(1)=0.
      X(2)=1.
      X(3)=0.
      Y(1)=0.
      Y(2)=0.
      Y(3)=1.
      C1(5)=1.
      C1(6)=1.
      C1(7)=0.
      C1(8)=1.
      C1(9)=1.
      C1(10)=1.
      C2(5)=1.
      C2(6)=0.
      C2(7)=1.
      C2(8)=0.
      C2(9)=0.
      C2(10)=0.
      X(4)=(X(1)+X(2)+X(3))/3.
      Y(4)=(Y(1)+Y(2)+Y(3))/3.
      DO 1 K=5,7
      M=K-3
      N=K-2
      IF(M-3)10,20,30
   30 M=M-3
   20 N=N-3
   10 X(K)=(X(M)+X(N))/2.
      Y(K)=(Y(M)+Y(N))/2.
    1 CONTINUE
      DO 4 K=8,10
      J=K-7
      X(K)=(X(J)+X(4))/2.
      Y(K)=(Y(J)+Y(4))/2.
    4 CONTINUE
      DO 5 K=1,4
      A(1,K,1)=1.
      A(2,K,1)=X(K)
      A(3,K,1)=Y(K)
      A(4,K,1)=X(K)*X(K)
      A(5,K,1)=X(K)*Y(K)
      A(6,K,1)=Y(K)*Y(K)
      A(7,K,1)=X(K)*X(K)*X(K)
      A(8,K,1)=Y(K)*Y(K)*Y(K)
      A(9,K,1)=X(K)*X(K)*Y(K)
      A(10,K,1)=X(K)*Y(K)*Y(K)
    5 CONTINUE
      DO 6 K=1,10
      A(1,K,2)=0.
      A(2,K,2)=1.
      A(3,K,2)=0.
      A(4,K,2)=2.*X(K)
      A(5,K,2)=Y(K)
      A(6,K,2)=0.
      A(7,K,2)=3.*X(K)*X(K)
      A(8,K,2)=0.
      A(9,K,2)=2.*X(K)*Y(K)
      A(10,K,2)=Y(K)*Y(K)
      A(1,K,3)=0.
      A(2,K,3)=0.
      A(3,K,3)=1.
      A(4,K,3)=0.
      A(5,K,3)=X(K)
      A(6,K,3)=2.*Y(K)
      A(7,K,3)=0.
      A(8,K,3)=3.*Y(K)*Y(K)
      A(9,K,3)=X(K)*X(K)
      A(10,K,3)=2.*X(K)*Y(K)
    6 CONTINUE
      DO 100 I=1,NN
      DO 100 J=1,NN
      S(I,J)=0.D0
  100 CONTINUE
      I=1
      L=1
  108 K=1
      N1=10
      N2=20
  107 DO 102 J=1,10
      M1=N1+J
      M2=N2+J
      S(I,M1)=A(J,K,L)
      N=I+1
      S(N,M2)=A(J,K,L)
  102 CONTINUE
      I=I+2
      IF(I-7)103,104,105
  103 K=K+1
      IF(K.EQ.2)GO TO 106
      N1=0
      N2=10
      GO TO 107
  106 N1=N1+10
      N2=0
      GO TO 107
  104 L=L+1
      GO TO 108
  105 IF(I-13)103,104,109
  109 IF(I-19)103,110,111
  111 CONTINUE
      STOP
  110 K=5
      N=0
  116 DO 113 J=1,10
      M=N+J
      S(I,M)=C1(K)*A(J,K,2)+C2(K)*A(J,K,3)
  113 CONTINUE
      I=I+1
      IF(I-21)114,114,115
  114 K=K+1
      N=N+10
      GO TO 116
  115 L=1
      K=4
  122 N=0
  121 DO 117 J=1,10
      M=N+J
      M1=N+10+J
      S(I,M)=A(J,K,L)
      S(I,M1)=-S(I,M)
  117 CONTINUE
      I=I+1
      IF(I-24)118,119,120
  118 N=N+10
      GO TO 121
  119 L=L+1
      GO TO 122
  120 IF(I-26)118,119,123
  123 IF(I-28)118,124,111
  124 K=8
      N1=10
      N2=20
  129 DO 125 J=1,10
      M1=N1+J
      M2=N2+J
      S(I,M1)=C1(K)*A(J,K,2)+C2(K)*A(J,K,3)
      S(I,M2)=-S(I,M1)
  125 CONTINUE
      I=I+1
      IF(I-30)126,126,127
  126 K=K+1
      IF(K.EQ.9) GO TO 128
      N2=10
      GO TO 129
  128 N1=0
      GO TO 129
  127 K=1
      DO 135 J=1,NN
      DO 135 I=1,NN
      RR(K)=S(I,J)
      K=K+1
  135 CONTINUE
      EPS=0.1E-15
      J=0
      DO 2016 K=1,17,2
      J=J+1
      DO 2017 I=1,NN
      AUS(I,J)=0.D0
      K1=K+1
      IF(I.EQ.K.OR.I.EQ.K1)AUS(I,J)=1.
 2017 CONTINUE
 2016 CONTINUE
      DO 2019 K=19,21
      J=J+1
      DO 2020 I=1,NN
      AUS(I,J)=0.D0
      IF(I.EQ.K)AUS(I,J)=1.D0
 2020 CONTINUE
 2019 CONTINUE
      DO 2021 J=1,NTOT
      DO 4000 I=1,NN
      R(I)=AUS(I,J)
 4000 CONTINUE
      DO 2001 KI=1,NNN
      AA(KI)=RR(KI)
 2001 CONTINUE
      N1=1
      CALL DLLSQ(AA,R,NN,NN,N1,XX,IPIV,EPS,IER,AUX)
      K=0
      DO 1000 I=1,NN
      K=K+1
 1000 SOL(I,J)=XX(K)
      AMAX=0.
      DO 4001 I=1,NN
      SUM=0.
      DO 4002 K=1,NN
      SUM=SUM+S(I,K)*SOL(K,J)
 4002 CONTINUE
      SUM=DABS(SUM-AUS(I,J))
      S1=SUM-AMAX
      IF(S1.GT.0)AMAX=SUM
 4001 CONTINUE
      DEN=12.
      DO 2030 I=1,NN
      COEF=SOL(I,J)
      KK=SIGN(1.,COEF)
      COEF=ABS(COEF)
      COEF=COEF*DEN
      NAUS=COEF+0.4
      COEF=NAUS*KK
      COEF=COEF/DEN
      SOL(I,J)=COEF
 2030 CONTINUE
 2021 CONTINUE
      DO 6000 I=1,NN
      DEP(I)=SOL(I,1)
      SOL(I,1)=SOL(I,3)
      SOL(I,3)=SOL(I,9)
      SOL(I,9)=DEP(I)
      DEP(I)=SOL(I,2)
      SOL(I,2)=SOL(I,6)
      SOL(I,6)=SOL(I,5)
      SOL(I,5)=DEP(I)
      DEP(I)=SOL(I,4)
      SOL(I,4)=SOL(I,10)
      SOL(I,10)=DEP(I)
      DEP(I)=SOL(I,7)
      SOL(I,7)=SOL(I,8)
      SOL(I,8)=SOL(I,12)
      SOL(I,12)=SOL(I,11)
      SOL(I,11)=DEP(I)
 6000 CONTINUE
      DO 5000 I=1,NN
      D=SQRT(2.)
      SOL(I,4)=SOL(I,4)*D
 5000 CONTINUE
      DO 1973 J=1,NTOT
      K1=2
      K2=3
      K=0
      DO 1974 IND=1,3
      I=IND+K
      DX(I,J)=SOL(K1,J)
      DX(I+1,J)=2.*SOL(K1+2,J)
      DX(I+2,J)=   SOL(K1+3,J)
      DX(I+3,J)=3.*SOL(K1+5,J)
      DX(I+4,J)=2.*SOL(K1+7,J)
      DX(I+5,J)=   SOL(K1+8,J)
      DY(I,J)=SOL(K2,J)
      DY(I+1,J)=   SOL(K2+2,J)
      DY(I+2,J)=2.*SOL(K2+3,J)
      DY(I+3,J)=   SOL(K2+6,J)
      DY(I+4,J)=2.*SOL(K2+7,J)
      DY(I+5,J)=3.*SOL(K2+5,J)
      K1=K1+10
      K2=K2+10
      K=K+5
 1974 CONTINUE
 1973 CONTINUE
      IND=0
      XC=X(5)
      YC=Y(5)
      DO 90 J=1,7
      VALX(J)=DERX(XC,YC,J,IND,DX)
      VALY(J)=DERY(XC,YC,J,IND,DY)
   90 CONTINUE
      IND=6
      XC=X(6)
      YC=Y(6)
      J=1
      VALY(8)=DERY(XC,YC,J,IND,DY)
      J=3
      VALY(9)=DERY(XC,YC,J,IND,DY)
      J=9
      VALY(10)=DERY(XC,YC,J,IND,DY)
      J=11
      VALY(11)=DERY(XC,YC,J,IND,DY)
      IND=12
      XC=X(7)
      YC=Y(7)
      J=5
      VALX( 8)=DERX(XC,YC,J,IND,DX)
      J=6
      VALX( 9)=DERX(XC,YC,J,IND,DX)
      J=9
      VALX(10)=DERX(XC,YC,J,IND,DX)
      J=10
      VALX(11)=DERX(XC,YC,J,IND,DX)
C
C      NPI=21    OPTIM
      A1(1)=0.33333333D0
      A1(2)=0.05961587D0
      A1(3)=0.47014206D0
      A1(4)=0.79742699D0
      A1(5)=0.10128651D0
      W1(1)=0.225D0
      W1(2)=0.13239415D0
      W1(3)=0.12593918D0
      DO 201 I=1,3
      ALFA(1,I)=A1(1)
  201 CONTINUE
      K=2
      KI=2
      DO 210 I=1,2
      ALFA(K,1)=A1(KI)
      ALFA(K,2)=A1(KI+1)
      ALFA(K,3)=A1(KI+1)
      ALFA(K+1,1)=A1(KI+1)
      ALFA(K+1,2)=A1(KI)
      ALFA(K+1,3)=A1(KI+1)
      ALFA(K+2,1)=A1(KI+1)
      ALFA(K+2,2)=A1(KI+1)
      ALFA(K+2,3)=A1(KI)
      K=K+3
      KI=KI+2
  210 CONTINUE
      PLA(1,1)=-3.
      PLA(1,2)=-3.
      PLA(1,3)=3.
      PLA(1,4)=2.
      PLA(1,5)=1.
      PLA(1,6)=-1.
      PLA(1,7)=1.
      PLA(1,8)=2.
      PLA(1,9)=-1.
      PLA(2,1)=-2.
      PLA(2,2)=-1.
      PLA(2,3)=1.
      PLA(2,4)=3.
      PLA(2,5)=0.
      PLA(2,6)=0.
      PLA(2,7)=-1.
      PLA(2,8)=1.
      PLA(2,9)=0.
      PLA(3,1)=-1.
      PLA(3,2)=-2.
      PLA(3,3)=1.
      PLA(3,4)=0.
      PLA(3,5)=3.
      PLA(3,6)=0.
      PLA(3,7)=1.
      PLA(3,8)=-1.
      PLA(3,9)=0.
      K1=0
      DO 203 IND=1,3
      W(1+K1)=W1(1)/6.D0
      DO 208 I=2,4
      W(I+K1)=W1(2)/6.D0
      W(I+3+K1)=W1(3)/6.D0
  208 CONTINUE
      N=-1
      DO 209 I=1,3
      DO 204 J=1,3
      PL(I,J)=PLA(IND,I+J+N)
  204 CONTINUE
      N=N+2
  209 CONTINUE
      CALL PUNT(PL,ALFA,XL)
      DO 215 L=1,7
      XQ(L+K1)=XL(L,1)
      YQ(L+K1)=XL(L,2)
  215 CONTINUE
      K1=K1+7
  203 CONTINUE
      END
