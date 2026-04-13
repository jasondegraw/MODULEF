      SUBROUTINE TRSLL(A13,A14,A15,MAT)
      REAL A13,A14,A15
      REAL MAT(4,4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT : MATRICE DE TRANSLATION
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/F3DUM/DUMMAT(4,4)
      REAL DUMMAT
C
      CALL MATUNI(DUMMAT)
      DUMMAT(1,4)=A13
      DUMMAT(2,4)=A14
      DUMMAT(3,4)=A15
      CALL PRDMAT(DUMMAT,MAT)
      END
