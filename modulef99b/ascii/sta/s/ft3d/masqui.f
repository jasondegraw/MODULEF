      SUBROUTINE MASQUI(XMIN,XMAX,YMIN,YMAX)
      REAL XMIN,XMAX,YMIN,YMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT :     DEFINI MASQUE EN ENTREE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      WITHNI(1)=XMIN
      WITHNI(2)=XMAX
      WITHNI(3)=YMIN
      WITHNI(4)=YMAX
      IF(XMAX-XMIN.EQ.0..OR.YMAX-YMIN.EQ.0.)THEN
        CALL BUG3D(17)
        WITHNI(1)=ONTOI(1)
        WITHNI(2)=ONTOI(2)
        WITHNI(3)=ONTOI(3)
        WITHNI(4)=ONTOI(4)
      ENDIF
      END
