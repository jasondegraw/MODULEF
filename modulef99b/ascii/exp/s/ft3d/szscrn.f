      SUBROUTINE SZSCRN(XMIN,XMAX,YMIN,YMAX)
      REAL V(4),XMIN,XMAX,YMIN,YMAX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : RENVOIE LA DEFINITION DE L'ECRAN DU TERMINAL COURANT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      INTEGER IBID(2)
      REAL BIDON(3)
C
      CALL PERFGN(17,V,V,BIDON,0,0,0,IBID,' ')
      XMIN=V(1)
      XMAX=V(2)
      YMIN=V(3)
      YMAX=V(4)
      SCREEN(1)=XMIN
      SCREEN(2)=XMAX
      SCREEN(3)=YMIN
      SCREEN(4)=YMAX
      CALL QNUMSQ
      END
