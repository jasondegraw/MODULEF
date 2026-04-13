      SUBROUTINE CAVAL(OBJET,PTREGA,ECHEL)
      REAL PTREGA(3),ECHEL
      EXTERNAL OBJET
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : VUE CAVALIERE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      COMMON/F3DLOK/IVERT,SIZX,SIZY,PMIL(2)
      INTEGER IVERT
      REAL PMIL,SIZX,SIZY
C
      REAL CX(3),CY(3),CZ(3),DX,DY,DZ,D
      DATA CX/1.4142136,1.,4./
      DATA CY/4.,1.4142136,2./
      DATA CZ/2.,4.,1.4142136/
C
      D=10000.
      DX=CX(IVERT)*D
      DY=CY(IVERT)*D
      DZ=CZ(IVERT)*D
      CALL NOPERS(.TRUE.)
      CALL CLIP(.TRUE.)
      CALL CLIP3(.FALSE.,.FALSE.)
      CALL MASQU2(-SIZX/ECHEL,SIZX/ECHEL,-SIZY/ECHEL,SIZY/ECHEL)
      CALL PUSH
      CALL NRMLST(PTREGA(1)+DX,PTREGA(2)+DY,PTREGA(3)+DZ,
     .PTREGA(1),PTREGA(2),PTREGA(3),IVERT)
      CALL PREPAR
      CALL OBJET
      CALL PULL
      END
