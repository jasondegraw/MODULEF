      SUBROUTINE TRSL(A,B,C)
      REAL A,B,C
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRANSLATION DE VECTEUR A B C
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      CALL TRSLL(A,B,C,MATSTK(1,1,INDSTK))
      END
