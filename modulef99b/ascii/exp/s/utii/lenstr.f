      INTEGER FUNCTION LENSTR(STR)
C ======================================================================
C BUT : RENVOYER LA LONGUEUR D'UNE CHAINE DE CARACTERES SANS COMPTER
C       LES BLANCS DE LA FIN
C ======================================================================
C ENTREE : STR : LA CHAINE DE CARACTERES
C SORTIE :
C     LONSTR : LONGUEUR SANS COMPTER LES BLANCS
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AVRIL 1988
C ======================================================================
C
      CHARACTER*(*) STR
C
      LONG = LEN(STR)
C
      DO 1 I = LONG , 1 , -1
         IF ( STR(I:I) .NE. ' ' ) THEN
            LENSTR = I
            RETURN
         ENDIF
    1 CONTINUE
      LENSTR = 0
      END
