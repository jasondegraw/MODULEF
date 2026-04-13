      SUBROUTINE MASQU2(XMIN,XMAX,YMIN,YMAX)
      REAL XMIN,XMAX,YMIN,YMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINI LE  MASQUE(2D) EN UNITEES UTILISATEURS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      WITHN(1)=XMIN
      WITHN(2)=XMAX
      WITHN(3)=YMIN
      WITHN(4)=YMAX
      CALL QNUMSQ
      END
