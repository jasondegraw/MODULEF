      FUNCTION ANALB4 (  I , J , NDSM , NTYB , B , NB , BD , BC , BCD )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     RECUPERATION D'UNE VALEUR DANS UN TABLEAU SELON LE TYPE
C ---       DE LA VARIABLE A LIRE
C ...................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 NOVEMBRE 1985
C ...................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C (I,J): TERME A ALLER LIRE DANS B4
C NDSM : DIMENSION PREMIER INDICE DES TABLEAUX
C NTYB : TYPE DU TABLEAU A LIRE
C B    : TABLEAU SIMPLE PRECISION
C NB   : IDEM EN ENTIER
C BD   : IDEM EN DOUBLE PRECISION
C BC   : IDEM EN COMPLEXE (NTYB=6)
C BCD  : IDEM EN DOUBLE COMPLEXE (NTYB=7)
      REAL ANALB4
      REAL B (  NDSM , * )
      DOUBLE PRECISION BD ( NDSM , * )
      INTEGER NB ( NDSM , * )
      COMPLEX BC ( NDSM , * )
      IF ( NTYB .EQ. 2 ) THEN
C    CAS REEL SIMPLE PRECISION NTYB = 2
         ANALB4 = B ( I , J )
      ELSE
         IF ( NTYB .EQ. 5 ) THEN
C    CAS REEL DOUBLE PRECISION NTYB = 5
            ANALB4 = BD ( I , J )
         ELSE
            IF ( NTYB .EQ. 1 ) THEN
C    CAS ENTIER (I*4) NTYB = 1
               ANALB4 = FLOAT ( NB ( I , J ) )
C           ELSE
C    AUTRE CAS NON VISUALISABLE
            END IF
         END IF
      END IF
      END
