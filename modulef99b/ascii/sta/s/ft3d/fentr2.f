      SUBROUTINE FENTR2(XMIN,XMAX,YMIN,YMAX)
      REAL XMIN,XMAX,YMIN,YMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINI LA FENETRE(2D) EN CENTIMETRES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      ONTO(1)=XMIN
      ONTO(2)=XMAX
      ONTO(3)=YMIN
      ONTO(4)=YMAX
      CALL QNUMSQ
      CALL CLIP(FCLIP)
      END
