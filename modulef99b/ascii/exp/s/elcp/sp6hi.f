      SUBROUTINE SP6HI(BE,NDSM,F)
C
C         PURPOSE
C
C         TO EVALUATE THE ELEMENTAL RIGHT-HAND SIDE OF THE ELEMENT
C         TRIAP6HI
C
C         USAGE
C
C         CALL SP6HI(BE,NDSM)
C
C         INPUT PARAMETERS
C
C         NDSM   - NUMBER OF THE RIGHT-HAND SIDES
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
C         BE     - (NDSM*28) DOUBLE PRECISION MATRIX CONTAINING THE
C                  VALUES OF THE NDSM ELEMENTAL RIGHT-HAND SIDES
C
C         SUBROUTINES AND FUNCTIONS SUBPROGRAM REQUIRED
C
C         PERMR
C
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       DIPARTIMENTO DI MATEMATICA DELL' UNIVERSITA'
C                       AND  I.A.N.-C.N.R. PAVIA - ITALIA
C                       JANUARY 1990
C
C**********************************************************************
      DOUBLE PRECISION BE,XQ,YQ,W,R,S,B,B6,AUX,ABR,ABS,EPS,F,FQ,
     &                 A11,A12,A13,A21,A22,A23,DETER,XA,YA,
     &                 A1,A2,A3,B31,B21,D1,D2,D3
      DIMENSION BE(NDSM,*),AUX(28),F(3),FQ(16)
      COMMON/THELA0/ I1,I2,I3,I4,A11,A12,A13,A21,A22,A23,DETER,XA(3),
     &               YA(3),N1(98),B(21,21),N(14)
      COMMON/THELA2/ B6(28,7),XQ(16),YQ(16),W(16)
C
      EPS=.1D-10
C
      A1=XA(2)*YA(3)-YA(2)*XA(3)
      A2=XA(3)*YA(1)-YA(3)*XA(1)
      A3=XA(1)*YA(2)-YA(1)*XA(2)
      B31=F(3)-F(1)
      B21=F(2)-F(1)
      D1=A21*B31-A22*B21
      D2=A11*B31-A12*B21
      D3=F(1)*A1+F(2)*A2+F(3)*A3
      DO 5 K=1,16
      FQ(K)=(D3-D1*XQ(K)+D2*YQ(K))/DETER
   5  CONTINUE
      DO 10 I=1,28
      DO 10 J=1,NDSM
  10  BE(J,I)=0.D0
      DO 60 I=1,NDSM
      DO 20 J=1,21
      DO 20 K=1,16
      R=XQ(K)
      S=YQ(K)
      ABR=DABS(R)
      ABS=DABS(S)
      IF(ABR.LT.EPS)R=0.D0
      IF(ABS.LT.EPS)S=0.D0
      BE(I,J)=BE(I,J)+W(K)*FQ(K)*
     &       ( B(1,J)+R*B(2,J)+S*B(3,J)+R**2*B(4,J)+R*S*B(5,J)+
     &S**2*B(6,J)+R**3*B(7,J)+R**2*S*B(8,J)+R*S**2*B(9,J)+
     &S**3*B(10,J)+R**4*B(11,J)+R**3*S*B(12,J)+R**2*S**2*B(13,J)+
     &R*S**3*B(14,J)+S**4*B(15,J)+R**5*B(16,J)+R**4*S*B(17,J)+
     &R**3*S**2*B(18,J)+R**2*S**3*B(19,J)+R*S**4*B(20,J)+
     &S**5*B(21,J))
  20  CONTINUE
      DO 30 J=1,7
      L=J+21
      DO 30 K=1,16
      R=XQ(K)
      S=YQ(K)
      ABR=DABS(R)
      ABS=DABS(S)
      IF(ABR.LT.EPS)R=0.D0
      IF(ABS.LT.EPS)S=0.D0
      BE(I,L)=BE(I,L)+W(K)*FQ(K)*
     &       ( B6(1,J)+R*B6(2,J)+S*B6(3,J)+R**2*B6(4,J)+R*S*B6(5,J)+
     &S**2*B6(6,J)+R**3*B6(7,J)+R**2*S*B6(8,J)+R*S**2*B6(9,J)+
     &S**3*B6(10,J)+R**4*B6(11,J)+R**3*S*B6(12,J)+R**2*S**2*B6(13,J)+
     &R*S**3*B6(14,J)+S**4*B6(15,J)+R**5*B6(16,J)+R**4*S*B6(17,J)+
     &R**3*S**2*B6(18,J)+R**2*S**3*B6(19,J)+R*S**4*B6(20,J)+
     &S**5*B6(21,J)+R**6*B6(22,J)+R**5*S*B6(23,J)+R**4*S**2*B6(24,J)+
     &R**3*S**3*B6(25,J)+R**2*S**4*B6(26,J)+R*S**5*B6(27,J)+
     &S**6*B6(28,J) )
  30  CONTINUE
C
      K=0
      DO 40 J=1,28
      K=K+1
  40  AUX(K)=BE(I,J)
C
      CALL PERMR(AUX,28,1,20,22)
      CALL PERMR(AUX,28,1,21,26)
      CALL PERMR(AUX,28,1,24,27)
      CALL PERMR(AUX,28,1,25,26)
      CALL PERMR(AUX,28,1,26,27)
      CALL PERMR(AUX,28,1,27,28)
C
      K=0
      DO 50 J=1,28
      K=K+1
  50  BE(I,J)=AUX(K)
 60   CONTINUE
      RETURN
      END
