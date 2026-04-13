      SUBROUTINE DESREM(NDIM,NDSM,XL,D,SM,S)
C
C       CE SOUS PROGRAMME RESOUT XLDXLT S=SM
C
      DIMENSION XL(8,8),D(8),SM(8,NDSM),S(8,NDSM),
     &            U(9)
      DOUBLE PRECISION XL,D,SM,S,U,A
C
C       DESCENTE XLU=SM
C
      DO 1 J=1,NDSM
          U(1)=SM(1,J)
      DO 10 I=2,NDIM
          A=SM(I,J)
          DO 100 K=1,I-1
          A=A-XL(I,K)*U(K)
 100       CONTINUE
      U(I)=A
 10   CONTINUE
C
C       MONTEE XLT S=(1/D)U
C
           S(NDIM,J)=U(NDIM)/D(NDIM)
           DO 20 I=NDIM-1,1,-1
           A=U(I)/D(I)
           DO 200 K=I+1,NDIM
 200           A=A-XL(K,I)*S(K,J)
           S(I,J)=A
 20        CONTINUE
 1         CONTINUE
      END
