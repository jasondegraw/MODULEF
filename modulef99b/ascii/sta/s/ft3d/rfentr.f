      SUBROUTINE RFENTR(XMIN,XMAX,YMIN,YMAX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINI LA FENETRE(2D) EN %
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL V(4),XMIN,XMAX,YMIN,YMAX
      INTEGER IBID(1)
      REAL BIDON(3)
C
      CALL PERFGN(17,V,V,BIDON,0,0,0,IBID,' ')
      D=MIN(V(2)-V(1),V(4)-V(3))/100.
      CALL FENTR2(V(1)+D*XMIN,V(1)+D*XMAX,V(3)+D*YMIN,V(3)+D*YMAX)
      END
