      SUBROUTINE DI(CHOSE)
      EXTERNAL CHOSE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F33D+
C  BUT :     DESSINE CHOSE DANS LES 3 VUES ET EN PERS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CALL FORMT2
C     FORMT2  FAIT UN PUSH
      CALL CHOSE
      CALL PULL
      CALL PUSH
      CALL FFACE
      CALL PREPAR
      CALL CHOSE
      CALL PULL
      CALL PUSH
      CALL FDROIT
      CALL PREPAR
      CALL CHOSE
      CALL PULL
      CALL PUSH
      CALL FDESSU
      CALL PREPAR
      CALL CHOSE
      CALL PULL
      END
