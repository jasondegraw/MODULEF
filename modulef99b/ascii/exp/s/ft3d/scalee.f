      SUBROUTINE SCALEE(A10,A11,A12,MAT)
      REAL A10,A11,A12,MAT(4,4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT : MATRICE DE MISE A L'ECHELLE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/F3DUM/DUMMAT(4,4)
      REAL DUMMAT
      include 'data_f3d.ins'
C
      CALL MATUNI(DUMMAT)
      DUMMAT(1,1)=A10
      DUMMAT(2,2)=A11
      DUMMAT(3,3)=A12
      CALL PRDMAT(DUMMAT,MAT)
      END
