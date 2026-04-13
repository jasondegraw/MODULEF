      SUBROUTINE SCSPT3(C2,WITHN,FREJET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT :   SCISSORING D'UN POINT  (3D)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     MASQUE=WITHN (XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX)
C     SI FREJET=TRUE  REJET DU POINT
      REAL  WITHN(6)
      REAL C2(4)
      LOGICAL FREJET
C
      CALL SCSPT2(C2,WITHN,FREJET)
      IF (FREJET) RETURN
      IF ((C2(3).LT.WITHN(5)).OR.(C2(3).GT.WITHN(6))) GOTO 1
      RETURN
1     CONTINUE
      FREJET=.TRUE.
      END
