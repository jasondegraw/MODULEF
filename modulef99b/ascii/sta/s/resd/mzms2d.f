      SUBROUTINE MZMS2D(A,N,I,B,NDSM,NIV,V,NBLOCB,NB3,NFBD,NEB,NOPB,K)
C **********************************************************************
C                            MZMS2D
C **********************************************************************
C  N1=0  =>  EXECUTION DE A(I,J)=0  J=1,N
C  N1>0  =>  EXECUTION DE A(I,J)=0  J=1,N
C            DE PLUS,SI NIV=3  EXECUTION DE  B(I)=B(I)-A(I,J)*V  J=1,N
C                                            (B ETANT SUR M.S.)
C   VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION X,V,A,B
      DIMENSION A(N,*),B(*),NB3(*)
      COMMON/DIAG/NN,N1
      L1=NB3(NBLOCB+1)
      IF(N1.GT.0) GOTO 5
      DO 1 J=1,N
    1  A(I,J)=0.D0
      RETURN
    5 DO 3 J=NN,N
        X=A(I,J)
        IF(NIV .EQ. 4) GOTO 3
         X=-X*V
         L=K+J
       IF(L.GT.L1) RETURN
       CALL NUPAG(L,NBLOCB,NB3,B,NFBD,NEB,NOPB)
        IB=(L-NB3(NOPB)-1)*NDSM
          DO 4 KK=1,NDSM
                           IB=IB+1
    4             B(IB)=B(IB)+X
    3  A(I,J)=0.D0
      END
