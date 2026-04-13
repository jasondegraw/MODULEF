      SUBROUTINE MZMS1D(A,B,N,J,NDSM,NIV,V,NBLOCB,NB3,NFBD,NEB,NOPB,K)
C **********************************************************************
C                            MZMS1D
C **********************************************************************
C  SI NIV=3   EXECUTE A(I,J)=0  I=1,N
C  SI NIV=3   EXECUTE B(I)=B(I)-A(I,J)*V  I=1,N (B SUR M.S.)
C  SI NIV=4  PAS DE MODIF. SUR B
C   VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION X,V,A,B
      DIMENSION A(N,*),B(*),NB3(*)
      COMMON/DIAG/NN,N1
      L1=NB3(NBLOCB+1)
      DO 1 I=1,NN
       X=A(I,J)
        IF(NIV.EQ.4)  GOTO 1
             X=-X*V
         L=K+I
       IF(L.GT.L1) RETURN
      CALL NUPAG(L,NBLOCB,NB3,B,NFBD,NEB,NOPB)
       IB=(L-NB3(NOPB)-1)*NDSM
                           DO 28 KK=1,NDSM
                           IB=IB+1
   28                       B(IB)=B(IB)+X
    1   A(I,J)=0.D0
      END
