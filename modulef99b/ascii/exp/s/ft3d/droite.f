      SUBROUTINE DROITE(OBJET,PTREGA,ECHEL)
      REAL PTREGA(3),ECHEL
      EXTERNAL OBJET
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : VUE DE DROITE , VERTICALE OY
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      COMMON/F3DLOK/IVERT,SIZX,SIZY,PMIL(2)
      INTEGER IVERT
      REAL SIZX,SIZY,PMIL,D
C
      D=10000.
      CALL NOPERS(.TRUE.)
      CALL CLIP(.TRUE.)
      CALL CLIP3(.FALSE.,.FALSE.)
      CALL MASQU2(-SIZX/ECHEL,SIZX/ECHEL,-SIZY/ECHEL,SIZY/ECHEL)
      CALL PUSH
      CALL NRMLST(PTREGA(1)+D,PTREGA(2),PTREGA(3),
     .PTREGA(1),PTREGA(2),PTREGA(3),2)
      CALL PREPAR
      CALL OBJET
      CALL PULL
      END
