      SUBROUTINE INV1GD(A,B,N)
C **********************************************************************
C                            INV1GD
C **********************************************************************
C BUT : RESOLUTION DE A*X=B  AVEC X PLACE EN B
C ---   A TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C       A ET X DE DIMENSION N*N
C       VERSION DOUBLE PRECISION
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION A,B,S
      DIMENSION A(N,*),B(N,*)
      DO 1 I=2,N
       I1=I-1
        DO 1 J=1,N
         S=0.D0
          DO 2 K=1,I1
    2       S=S+A(I,K)*B(K,J)
         B(I,J)=B(I,J)-S
    1 CONTINUE
      END
