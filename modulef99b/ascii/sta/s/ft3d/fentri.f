      SUBROUTINE FENTRI(XMIN,XMAX,YMIN,YMAX)
      REAL XMIN,XMAX,YMIN,YMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT :     DEFINI LA FENETRE EN ENTREE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      INTEGER IBID(1)

      ONTOI(1)=XMIN
      ONTOI(2)=XMAX
      ONTOI(3)=YMIN
      ONTOI(4)=YMAX
      IF(XMAX-XMIN.EQ.0..OR.YMAX-YMIN.EQ.0.)THEN
        CALL BUG3D(18)
        CALL ITRCTG(8,ONTOI,ONTOI,ONTOI,IBID,IBID,IBID,' ')
      ENDIF
      END
