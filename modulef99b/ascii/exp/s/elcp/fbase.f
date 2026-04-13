      SUBROUTINE FBASE(X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES POLYNOMES DE BASE POUR L' ELEMENT DE PLAQUE
C        TRIACLTR (ELEMENT DE CLOUGH-TOCHER REDUIT)
C  PARAMETRES D'ENTREE
C        X,Y - COORDONNEES DES POINTS DE L' ELEMENT
C  PARAMETRE RESULTAT
C        SOL - MATRICE DES COEFFICIENTS DES POLYNOMES DE BASE
C        COMMON/THELA0/N(14),SOL(30,9),NN(740)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR - ** C. CHINOSI ** - ISTITUTO DI MATEMATICA -
C                                   PAVIA - OCTOBRE 1982
C ....................................................................
      DOUBLE PRECISION DETER,DETER3
      DIMENSION ETA(3),A(3),B(3),C(3),S(10,10),R(9,10),AUS(9,10)
      DIMENSION X(*),Y(*)
      COMMON/THELA0/N1(12),DETER,SOL(30,9),NNN(740)
      DO 10 J=1,10
      DO 10 I=1,9
   10 R(I,J)=0.
      EL1=(X(2)-X(3))*(X(2)-X(3))+(Y(2)-Y(3))*(Y(2)-Y(3))
      EL2=(X(3)-X(1))*(X(3)-X(1))+(Y(3)-Y(1))*(Y(3)-Y(1))
      EL3=(X(1)-X(2))*(X(1)-X(2))+(Y(1)-Y(2))*(Y(1)-Y(2))
      ETA(1)=(EL3-EL2)/EL1
      ETA(2)=(EL1-EL3)/EL2
      ETA(3)=(EL2-EL1)/EL3
      DO 1 I=1,3
      I1=I+1
      I2=I+2
      IF(I1.GT.3)I1=I1-3
      IF(I2.GT.3)I2=I2-3
      A(I)=Y(I1)-Y(I2)
      B(I)=X(I2)-X(I1)
      C(I)=X(I1)*Y(I2)-X(I2)*Y(I1)
    1 CONTINUE
      N=0
      NN=0
      N2=0
      DO 8 I=1,3
      DO 3 K=1,3
      L=N+K
      IF(L.GT.3)L=L-3
      A1=A(L)
      B1=B(L)
      C1=C(L)
      A2=A1*A1
      B2=B1*B1
      C2=C1*C1
      S(K,1)=C1*C2
      S(K,2)=3.*C2*A1
      S(K,3)=3.*C2*B1
      S(K,4)=3.*A2*C1
      S(K,5)=6.*A1*B1*C1
      S(K,6)=3.*B2*C1
      S(K,7)=A2*A1
      S(K,8)=B2*B1
      S(K,9)=3.*A2*B1
      S(K,10)=3.*B2*A1
      K2=2*K+1
      L3=L+3
      DO 2 J=1,2
      KK=K2+J
      LL=L3-J
      IF(LL.GT.3)LL=LL-3
      S(KK,1)=C2*C(LL)
      S(KK,2)=C2*A(LL)+2.*A1*C1*C(LL)
      S(KK,3)=C2*B(LL)+2.*B1*C1*C(LL)
      S(KK,4)=A2*C(LL)+2.*A1*C1*A(LL)
      S(KK,5)=2.*(A1*B1*C(LL)+A1*C1*B(LL)+B1*C1*A(LL))
      S(KK,6)=B2*C(LL)+2.*B1*C1*B(LL)
      S(KK,7)=A2*A(LL)
      S(KK,8)=B2*B(LL)
      S(KK,9)=A2*B(LL)+2.*A1*B1*A(LL)
      S(KK,10)=B2*A(LL)+2.*A1*B1*B(LL)
    2 CONTINUE
    3 CONTINUE
      S(10,1)=C(1)*C(2)*C(3)
      S(10,2)=C(1)*A(2)*C(3)+C(1)*C(2)*A(3)+A(1)*C(2)*C(3)
      S(10,3)=B(1)*C(2)*C(3)+C(1)*C(2)*B(3)+C(1)*B(2)*C(3)
      S(10,4)=A(1)*C(2)*A(3)+C(1)*A(2)*A(3)+A(1)*A(2)*C(3)
      S(10,5)=B(1)*C(2)*A(3)+C(1)*B(2)*A(3)+A(1)*C(2)*B(3)+
     +C(1)*A(2)*B(3)+A(1)*B(2)*C(3)+B(1)*A(2)*C(3)
      S(10,6)=B(1)*C(2)*B(3)+C(1)*B(2)*B(3)+B(1)*B(2)*C(3)
      S(10,7)=A(1)*A(2)*A(3)
      S(10,8)=B(1)*B(2)*B(3)
      S(10,9)=A(1)*B(2)*A(3)+A(1)*A(2)*B(3)+B(1)*A(2)*A(3)
      S(10,10)=B(1)*B(2)*A(3)+A(1)*B(2)*B(3)+B(1)*A(2)*B(3)
      I1=I+1
      I2=I+2
      IF(I1.GT.3)I1=I1-3
      IF(I2.GT.3)I2=I2-3
      E0=ETA(I)
      E1=ETA(I1)
      E2=ETA(I2)
      R(1,1)=-0.5*(E1-E2)
      R(2,1)=0.5*(1.-2.*E0-E2)
      R(3,1)=0.5*(1.+2.*E0+E1)
      R(4,1)=-0.25*(1.+E1)
      R(5,1)=-0.25*(1.-E2)
      R(6,1)=-R(5,1)
      R(7,1)=-0.5*E0
      R(8,1)=-R(7,1)
      R(9,1)=-R(4,1)
      R(2,2)=1.
      R(3,3)=1.
      R(1,4)=1.5*(3.+E1)
      R(2,4)=-1.5*(1.-E0)
      R(3,4)=-1.5*(E0+E1)
      R(4,4)=0.25*(5.+3.*E1)
      R(5,4)=0.5
      R(6,4)=-0.5
      R(7,4)=-0.25*(1.-3.*E0)
      R(8,4)=-R(7,4)
      R(9,4)=-0.25*(1.+3.*E1)
      R(1,5)=1.5*(3.-E2)
      R(2,5)=1.5*(E0+E2)
      R(3,5)=-1.5*(1.+E0)
      R(4,5)=0.5
      R(5,5)=0.25*(5.-3.*E2)
      R(6,5)=-0.25*(1.-3.*E2)
      R(7,5)=0.25*(1.+3.*E0)
      R(8,5)=-R(7,5)
      R(9,5)=-0.5
      R(2,6)=3.
      R(6,6)=1.
      R(2,7)=3.
      R(7,7)=1
      R(3,8)=3.
      R(8,8)=1.
      R(3,9)=3.
      R(9,9)=1.
      R(2,10)=3.*(1.-E0)
      R(3,10)=3.*(1.+E0)
      R(6,10)=1.
      R(7,10)=0.5*(1.-3.*E0)
      R(8,10)=0.5*(1.+3.*E0)
      R(9,10)=1.
      DO 5 J=1,9
      DO 5 K=1,10
      SUM=0.
      DO 4 L1=1,10
      SUM=SUM+R(J,L1)*S(L1,K)
    4 CONTINUE
      AUS(J,K)=SUM
    5 CONTINUE
      KJ=1
      DO 7 J=1,3
      IN=J+N2
      IF(IN.GT.3)IN=IN-3
      IF(IN.GT.3)IN=IN-3
      IN2=2*IN+2
      J1=J+1
      J2=J+2
      IF(J1.GT.3)J1=J1-3
      IF(J2.GT.3)J2=J2-3
      DO 6 K=1,10
      KI=K+NN
      SOL(KI,KJ)=AUS(IN,K)
      SOL(KI,KJ+1)=(X(J2)-X(J))*AUS(IN2,K)+(X(J1)-X(J))*AUS(IN2+1,K)
      SOL(KI,KJ+2)=(Y(J2)-Y(J))*AUS(IN2,K)+(Y(J1)-Y(J))*AUS(IN2+1,K)
    6 CONTINUE
      KJ=KJ+3
    7 CONTINUE
      NN=NN+10
      N2=N2+2
      N=N+1
    8 CONTINUE
      DETER3=DETER*DETER*DETER
      DO 9 J=1,9
      DO 9 I=1,30
    9 SOL(I,J)=SOL(I,J)/DETER3
      END
