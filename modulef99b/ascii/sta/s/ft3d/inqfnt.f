      SUBROUTINE INQFNT(XMIN,XMAX,YMIN,YMAX)
      REAL XMIN,XMAX,YMIN,YMAX
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT : RETOURNE LA VALEUR DE LA FENETRE COURANTE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      XMIN=ONTO(1)
      XMAX=ONTO(2)
      YMIN=ONTO(3)
      YMAX=ONTO(4)
      END
