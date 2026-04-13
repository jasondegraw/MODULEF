      SUBROUTINE CROUT9(G,XL,D,NDIM)
C
C      DECOMPOSITION DE CROUT DE XLA MATRICE G SYMETRIQUE
C
      DIMENSION G(8,8),XL(8,8),D(8)
      DOUBLE PRECISION G,XL,D,A
C
      D(1)=G(1,1)
      XL(1,1)=1.D0
      A=G(1,1)
      DO 1 J=2,NDIM
 1       XL(J,1)=G(1,J)/A
C
      DO 2 I=2,NDIM-1
         A=G(I,I)
         DO 20 K=1,I-1
 20         A=A-XL(I,K)**2*D(K)
            D(I)=A
            XL(I,I)=1.D0
         DO 21 J=I+1,NDIM
            A=G(I,J)
            DO 210 K=1,I-1
 210        A=A-XL(I,K)*D(K)*XL(J,K)
 21         XL(J,I)=A/D(I)
 2    CONTINUE
C
      A=G(NDIM,NDIM)
      DO 3 K=1,NDIM-1
 3      A=A-XL(NDIM,K)**2*D(K)
      D(NDIM)=A
      XL(NDIM,NDIM)=1.D0
      END
