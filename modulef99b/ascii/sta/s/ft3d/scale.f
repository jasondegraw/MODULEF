      SUBROUTINE SCALE(A,B,C)
      REAL A,B,C
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CHANGEMENT D'ECHELLE SUIVANT LES AXES OX(A) OY(B) OZ(C)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      CALL SCALEE(A,B,C,MATSTK(1,1,INDSTK))
      END
