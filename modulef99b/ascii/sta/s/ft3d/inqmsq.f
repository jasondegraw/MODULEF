      SUBROUTINE INQMSQ(XMIN,XMAX,YMIN,YMAX)
      REAL XMIN,XMAX,YMIN,YMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT :   RETOURNE LA VALEUR DU MASQUE COURANT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      XMIN=WITHN(1)
      XMAX=WITHN(2)
      YMIN=WITHN(3)
      YMAX=WITHN(4)
      END
