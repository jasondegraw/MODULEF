      SUBROUTINE MASQU3(ZMIN,ZMAX)
      REAL ZMIN,ZMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINI LA PROFONDEUR DU CLIPPING CONIQUE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      WITHN3(5)=ZMIN
      WITHN3(6)=ZMAX
      END
