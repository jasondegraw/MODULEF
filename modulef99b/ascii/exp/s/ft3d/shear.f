      SUBROUTINE SHEAR(A,B,C)
      REAL A,B,C
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINIT UN CISAILLEMENT X' = X + B*Y + C*Z
C  ---                 Y' = A*X + Y + C*Z  Z' = A*X + B*Y + Z
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      CALL SHEARR(A,B,C,MATSTK(1,1,INDSTK))
      END
