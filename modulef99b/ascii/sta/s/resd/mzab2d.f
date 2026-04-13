       SUBROUTINE MZAB2D(A,N,I,B,NDSM,NIV,V)
C **********************************************************************
C                            MZAB2D
C **********************************************************************
C  N1=0  =>  EXECUTION DE A(I,J)=0  J=1,N
C  N1>0  =>  EXECUTION DE A(I,J)=0  J=1,N
C            DE PLUS,SI NIV=3  EXECUTION DE  B(I)=B(I)-A(I,J)*V  J=1,N
C   VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION X,V,A,B
      DIMENSION A(N,*),B(*)
      COMMON/DIAG/NN,N1
      IF(N1.GT.0) GOTO 5
      DO 1 J=1,N
    1  A(I,J)=0.D0
      RETURN
    5 IB=1
      DO 3 J=NN,N
        X=A(I,J)
        IF(NIV .EQ. 4) GOTO 3
         X=-X*V
          DO 4 K=1,NDSM
          B(IB)=B(IB)+X
    4     IB=IB+1
    3  A(I,J)=0.D0
      END
