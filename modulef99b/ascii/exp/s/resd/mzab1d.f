       SUBROUTINE MZAB1D(A,B,N,J,NDSM,NIV,V)
C **********************************************************************
C                            MZAB1D
C **********************************************************************
C  SI NIV=3   EXECUTE A(I,J)=0  I=1,N
C  SI NIV=3   EXECUTE B(I)=B(I)-A(I,J)*V  I=1,N
C  SI NIV=4  PAS DE MODIF. SUR B
C   VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION X,V,A,B
      DIMENSION A(N,*),B(*)
      COMMON/DIAG/NN,N1
      IB=1
      DO 1 I=1,NN
       X=A(I,J)
        IF(NIV.EQ.4)  GOTO 1
         X=-X*V
          DO 2 K=1,NDSM
          B(IB)=B(IB)+X
    2      IB=IB+1
    1   A(I,J)=0.D0
      END
