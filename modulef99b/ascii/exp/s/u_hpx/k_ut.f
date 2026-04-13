      CHARACTER*80 FUNCTION K_UT()
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER LE NOM DE L UTILISATEUR
C     *** VERSION HP-UX ***
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MICHEL AUBOURG : LCOM LA356 LIMOGES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
$ALIA+ C_NOM='C_NOM'(%REF)
      CHARACTER*9 NOM
      CALL C_NOM(NOM)
      K_UT = NOM
      END
