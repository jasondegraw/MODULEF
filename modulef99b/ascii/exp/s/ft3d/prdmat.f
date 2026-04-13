      SUBROUTINE  PRDMAT(MAT1,MAT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT : PRODUIT MATRICIEL ( 4 * 4 )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL MAT(4,4),MAT2(4,4),MAT1(4,4)
      INTEGER M,L,K
C     MAT2=MAT1*MAT
C     MAT=MAT2
C
      DO 2 M=1,4
        DO 2 L=1,4
          MAT2(M,L)=0.
          DO 1 K=1,4
            MAT2(M,L)=MAT2(M,L)+MAT1(M,K)*MAT(K,L)
1         CONTINUE
2     CONTINUE
      DO 4 M=1,4
        DO 4 L=1,4
          MAT(M,L)=MAT2(M,L)
4     CONTINUE
      END
