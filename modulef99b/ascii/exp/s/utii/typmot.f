      SUBROUTINE TYPMOT(ITYPE,NBREMO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LE NOMBRE DE MOTS D'UNE VARIABLE DE TYPE ITYPE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MTYPE(5:7)
      DATA MTYPE /2,2,4/
      IF(ITYPE.GE.5.AND.ITYPE.LE.7) THEN
         NBREMO = MTYPE(ITYPE)
      ELSE
         NBREMO = 1
      ENDIF
      END
