      SUBROUTINE ROT(I,ALPHA)
      INTEGER I
      REAL ALPHA
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : ROTATION D'ANGLE ALPHA AUTOUR DE L'AXE I ( 1 = OX ... )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      CALL ROTT(I,ALPHA,MATSTK(1,1,INDSTK))
      END
