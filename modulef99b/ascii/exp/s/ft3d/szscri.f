      SUBROUTINE SZSCRI(XMIN,XMAX,YMIN,YMAX)
      REAL XMIN,XMAX,YMIN,YMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT :     RENVOI LA TAILLE DE LA TABLETTE EN C.M.
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      REAL V(4)
      INTEGER IBID(1)
C
      CALL ITRCTG(8,V,V,V,IBID,IBID,IBID,' ')
      XMIN=V(1)
      XMAX=V(2)
      YMIN=V(3)
      YMAX=V(4)
      END
