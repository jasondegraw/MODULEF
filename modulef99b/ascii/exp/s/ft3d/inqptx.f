      SUBROUTINE INQPTX(TAIL,SENS,JEUX)
      REAL TAIL,SENS
      INTEGER JEUX
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : RENVOIE  TAILLE, ORIENTATION ET JEUX DE CARACTERE DU TEXTE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'

      TAIL=TXTAIL
      SENS=TXSENS
      JEUX=TXJEUX
      END
