      SUBROUTINE TRANSF(MAT)
      REAL MAT(4,4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRANSFORMATION LINEAIRE DE MATRICE MAT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      CALL PRDMAT(MAT,MATSTK(1,1,INDSTK))
      END
