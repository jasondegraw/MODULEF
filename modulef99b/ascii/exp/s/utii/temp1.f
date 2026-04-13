      FUNCTION TEMP1(M,T)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   FONCTION INTERPRETEE POUR TEMPS DE EVOLGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      COMMON/EVOLIN/IFON
      CALL FON1RR(M,IFON,T,R,ICODE)
      TEMP1 = R
      END
