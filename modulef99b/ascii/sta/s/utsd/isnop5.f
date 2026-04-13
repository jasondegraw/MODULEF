      FUNCTION ISNOP5(NOP5,INOP5,NCOPNP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : INOP5 POINTE SUR UN ELEMENT DECRIT DANS LE TABLEAU
C  ---   NOP5 D'UNE S.D. NOPO
C       LA VALEUR RETOURNEE EST L'INDICE DE L'ELEMENT SUIVANT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  NOP5   : TABLEAU DE LA S.D. NOPO
C  INOP5  : INDICE D'ENTREE
C  NCOPNP : NUL SI POINTS ET NOEUDS NE SONT PAS CONFONDUS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : LAUG PATRICK - IRIA - 14/10/77
C  ...................................................................
      DIMENSION NOP5(*)
C     ---   ON FAIT POINTER ISNOP5 SUR LE MOT QUI SUIT NONO(NNO)
      ISNOP5 = INOP5+NOP5(INOP5+3)+4
C     ---   SI NCOPNP = 0, AJOUTER LA TAILLE DE NOPOI ET NPO
      IF (NCOPNP.EQ.0) ISNOP5 = ISNOP5+NOP5(ISNOP5)+1
C     ---   AJOUTER LE NOMBRE DE MOTS ASSOCIES
      ISNOP5 = ISNOP5+NOP5(INOP5+1)
      END
