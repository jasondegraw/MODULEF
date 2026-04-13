      DOUBLE PRECISION FUNCTION D_D_CP()
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER LE TEMPS  CPU ECOULE DEPUIS LE DERNIER APPEL A D_D_CP
C     *** VERSION HP-UX ***
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MICHEL AUBOURG : LCOM LA 356 LIMOGES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
$ALIA+ C_TEMPS='C_TEMPS'(%REF,%REF,%REF,%REF)
      INTEGER TEMPS0,TEMPS1,CPU0,CPU1
      DOUBLE PRECISION SMIC
      DATA SMIC/6.0D-05/
      CALL C_TEMPS(TEMPS0,TEMPS1,CPU0,CPU1)
      D_D_CP = CPU1 / SMIC
      END
