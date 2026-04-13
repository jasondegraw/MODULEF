C-----------------------------------------------------------------------
      INTEGER FUNCTION HCODA2(IKEY)
      INTEGER IKEY(4),I,K
      EXTERNAL IEOR
      INTEGER IEOR
C
      K=0
      DO 1 I=1,3
      K=IEOR(K,IKEY(I))
1     CONTINUE
      K=IABS(K)
      HCODA2=MOD(K,124)+1
C     POUR TESTER LES COLISIONS
C      HCODA2=1
      RETURN
      END
