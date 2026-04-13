      SUBROUTINE  SCSPT2(C2,WITHN,FREJET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT :     SCISSORING D'UN POINT  (2D)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     MASQUE=WITHN (XMIN,XMAX,YMIN,YMAX)
C     SI FREJET=TRUE  REJET DU POINT  C2
      REAL WITHN(4)
      REAL C2(4)
      LOGICAL FREJET
C
      FREJET=.FALSE.
      IF ((C2(1).LT.WITHN(1)).OR.(C2(1).GT.WITHN(2))
     X .OR.(C2(2).LT.WITHN(3)).OR.(C2(2).GT.WITHN(4)))GOTO 1
      RETURN
1     CONTINUE
      FREJET=.TRUE.
      END
