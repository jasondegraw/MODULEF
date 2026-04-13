      SUBROUTINE RP6HI(AEE,ENU)
C
C         PURPOSE
C
C         TO EVALUATE THE ELEMENTAL STIFFNESS  MATRIX OF THE ELEMENT
C         TRIAP6HI
C
C         USAGE
C
C         CALL RP6HI(AEE,ENU)
C
C         INPUT PARAMETERS
C
C         ENU    - POISSON RATIO
C
C         B,B6   - MATRICES CONTAINING THE COEFFICIENTS OF THE BASIS
C                  FUNCTIONS (SEE SUBROUTINE CALCFB)
C         XQ,YQ  - COORDINATES OF THE INTEGRATING POINTS
C         W      - WEIGHTS OF THE QUADRATURE FORMULA (SEE SUBROUTINE
C                  QUAD)
C         THEY ARE IN TWO LABELLED COMMON STATEMENT
C         COMMON/THELA0/ N1(128),B(21,21),N(14)
C         COMMON/THELA2/ B6(28,7),XQ(16),YQ(16),W(16)
C
C         OUTPUT PARAMETERS
C
C         AEE    - DOUBLE PRECISION VECTOR CONTAINING THE UPPER
C                  TRIANGULAR PART OF THE STIFFNESS MATRIX ON CURRENT
C                  ELEMENT, LOADED COLUMN-WISE
C
C         SUBROUTINES AND FUNCTIONS SUBPROGRAM REQUIRED
C
C         PERMC, PERMR
C
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       DIPARTIMENTO DI MATEMATICA DELL' UNIVERSITA'
C                       AND  I.A.N.-C.N.R. PAVIA - ITALIA
C                       JANUARY 1990
C
C**********************************************************************
      DOUBLE PRECISION XQ,YQ,W,B,B6,ENU,P1,Q1,Q2,Q3,R1,R2,R3,S1,S2,S3
     &                ,T1,T2,T3,W1,W2,W3,W4,W5,AEE,X,Y,DX,DXY,DY
     &                ,SS1,SS2,SS3,SS4,SS5,EPS,ABX,ABY,A,AUX
      DIMENSION AEE(*),DX(16,28),DXY(16,28),DY(16,28),A(28,28),AUX(784)
      COMMON/THELA0/ N1(128),B(21,21),N(14)
      COMMON/THELA2/ B6(28,7),XQ(16),YQ(16),W(16)
C
      DO 10 I=1,406
  10  AEE(I)=0.D0
      EPS=1.D-12
      DO 20 J=1,21
      DO 20 K=1,16
      X=XQ(K)
      Y=YQ(K)
      ABX=DABS(X)
      ABY=DABS(Y)
      IF(ABX.LT.EPS)X=0.D0
      IF(ABY.LT.EPS)Y=0.D0
      DX(K,J)=2.*B(4,J)+6.*X*B(7,J)+2.*Y*B(8,J)+12.*X**2*B(11,J)+
     &6.*X*Y*B(12,J)+2.*Y**2*B(13,J)+20.*X**3*B(16,J)+
     &12.*X**2*Y*B(17,J)+6.*X*Y**2*B(18,J)+2.*Y**3*B(19,J)
      DY(K,J)=2.*B(6,J)+2.*X*B(9,J)+6.*Y*B(10,J)+2.*X**2*B(13,J)+
     &6.*X*Y*B(14,J)+12.*Y**2*B(15,J)+2.*X**3*B(18,J)+6.*X**2*Y*B(19,J)+
     &12.*X*Y**2*B(20,J)+20.*Y**3*B(21,J)
      DXY(K,J)=B(5,J)+2.*X*B(8,J)+2.*Y*B(9,J)+3.*X**2*B(12,J)+
     &4.*X*Y*B(13,J)+3.*Y**2*B(14,J)+4.*X**3*B(17,J)+
     &6.*X**2*Y*B(18,J)+6.*X*Y**2*B(19,J)+4.*Y**3*B(20,J)
  20  CONTINUE
      IJ=0
      DO 40 J=22,28
      DO 30 K=1,16
      L=J-21
      X=XQ(K)
      Y=YQ(K)
      ABX=DABS(X)
      ABY=DABS(Y)
      IF(ABX.LT.EPS)X=0.D0
      IF(ABY.LT.EPS)Y=0.D0
      DX(K,J)=2.*B6(4,L)+6.*X*B6(7,L)+2.*Y*B6(8,L)+12.*X**2*B6(11,L)+
     &6.*X*Y*B6(12,L)+2.*Y**2*B6(13,L)+20.*X**3*B6(16,L)+
     &12.*X**2*Y*B6(17,L)+6.*X*Y**2*B6(18,L)+2.*Y**3*B6(19,L)
     &+30.*X**4*B6(22,L)+20.*X**3*Y*B6(23,L)+12.*X**2*Y**2*B6(24,L)+
     &6.*X*Y**3*B6(25,L)+2.*Y**4*B6(26,L)
      DY(K,J)=2.*B6(6,L)+2.*X*B6(9,L)+6.*Y*B6(10,L)+2.*X**2*B6(13,L)+
     &6.*X*Y*B6(14,L)+12.*Y**2*B6(15,L)+2.*X**3*B6(18,L)
     &+6.*X**2*Y*B6(19,L)+12.*X*Y**2*B6(20,L)+20.*Y**3*B6(21,L)
     &+2.*X**4*B6(24,L)+6.*X**3*Y*B6(25,L)+12.*X**2*Y**2*B6(26,L)+
     &20.*X*Y**3*B6(27,L)+30.*Y**4*B6(28,L)
      DXY(K,J)=B6(5,L)+2.*X*B6(8,L)+2.*Y*B6(9,L)+3.*X**2*B6(12,L)+
     &4.*X*Y*B6(13,L)+3.*Y**2*B6(14,L)+4.*X**3*B6(17,L)+
     &6.*X**2*Y*B6(18,L)+6.*X*Y**2*B6(19,L)+4.*Y**3*B6(20,L)
     &+5.*X**4*B6(23,L)+8.*X**3*Y*B6(24,L)+9.*X**2*Y**2*B6(25,L)+
     &8.*X*Y**3*B6(26,L)+5.*Y**4*B6(27,L)
 30   CONTINUE
 40   CONTINUE
      DO 70 J=1,28
      DO 60 I=1,J
      IJ=IJ+1
      DO 50 K=1,16
      SS1=DX(K,I)*DX(K,J)*W(K)
      SS2=DXY(K,I)*DXY(K,J)*W(K)
      SS3=DY(K,I)*DY(K,J)*W(K)
      SS4=DX(K,I)*DY(K,J)*W(K)
      SS5=DY(K,I)*DX(K,J)*W(K)
      AEE(IJ)=AEE(IJ)+SS1+SS3+2.*(1.-ENU)*SS2+ENU*(SS4+SS5)
 50   CONTINUE
 60   CONTINUE
 70   CONTINUE
C
      K=0
      DO 80 J=1,28
      DO 80 I=1,J
      K=K+1
      A(I,J)=AEE(K)
 80   A(J,I)=AEE(K)
C
      K=0
      DO 90 J=1,28
      DO 90 I=1,28
      K=K+1
 90   AUX(K)=A(I,J)
C
      CALL PERMC(AUX,28,20,22)
      CALL PERMC(AUX,28,21,26)
      CALL PERMC(AUX,28,24,27)
      CALL PERMC(AUX,28,25,26)
      CALL PERMC(AUX,28,26,27)
      CALL PERMC(AUX,28,27,28)
      CALL PERMR(AUX,28,28,20,22)
      CALL PERMR(AUX,28,28,21,26)
      CALL PERMR(AUX,28,28,24,27)
      CALL PERMR(AUX,28,28,25,26)
      CALL PERMR(AUX,28,28,26,27)
      CALL PERMR(AUX,28,28,27,28)
C
      K=0
      DO 100 J=1,28
      DO 100 I=1,28
      K=K+1
 100  A(I,J)=AUX(K)
C
      K=0
      DO 110 J=1,28
      DO 110 I=1,J
      K=K+1
      AEE(K)=A(I,J)
 110  CONTINUE
      RETURN
      END
