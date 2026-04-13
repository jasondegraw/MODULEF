      SUBROUTINE  TRSFO1(PT,MAT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT :  MULTIPLIE LE VECTEUR PT PAR LA MATRICE MAT
C  ---    PT = PT * MAT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL MAT(4,4)
      REAL PT(4),PTP(4)
      INTEGER K,L
C
      DO 2 K=1,4
      PTP(K)=0.
      DO 1 L=1,4
      PTP(K)=PTP(K)+MAT(K,L)*PT(L)
1     CONTINUE
2     CONTINUE
      DO 3 L=1,4,1
      PT(L)=PTP(L)
3     CONTINUE
      END
