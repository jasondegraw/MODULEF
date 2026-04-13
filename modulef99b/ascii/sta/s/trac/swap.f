      SUBROUTINE SWAP( CPOLY , CNOD )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     REORIENTATION DES POLYGONES DANS LE PLAN SI NECESSAIRE
C ---       ET VERIFICATION DES MOTS A SUIVRE
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 17 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  CPOLY   : DEFINITION DU POLYGONE PLAN
C  CNOD    : COORDONNEES DES SOMMETS
C ....................................................................
      DIMENSION CNOD(2,*)
      INTEGER   CPOLY(*)
C 1- RECHERCHE DU NUMERO DES 3 PREMIERS SOMMETS DU POLYGONE
      INC  = CPOLY ( 4 )
      NMAE = CPOLY ( 2 )
C 1- RECHERCHE DU NUMERO DES 3 PREMIERS SOMMETS DU POLYGONE
      I1   = CPOLY ( 5 )
      I2   = CPOLY ( 6 )
      I3   = CPOLY ( 7 )
C 2- RECHERCHE DU SENS DE PARCOURS DES SOMMETS DU POLYGONE
      SENS = ( CNOD(1,I2) - CNOD(1,I1) ) * ( CNOD(2,I3) - CNOD(2,I2) )
     +     - ( CNOD(1,I3) - CNOD(1,I2) ) * ( CNOD(2,I2) - CNOD(2,I1) )
C 3- INVERSION DU SENS DE PARCOURS DES SOMMETS DU POLYGONE SI SENS<0
      IF( SENS .LT. 0. ) THEN
C   3-1 INITIALISATION
         NFIN = INC / 2
         I1  = 5 + INC
         I2  = I1 + INC
         I3  = I2 + INC + 1
         DO 1 I = 1 , NFIN
C   3-2 INVERSION DU SENS DE ROTATION SUR LES SOMMETS
            ISWAP = CPOLY ( 4 + I )
            CPOLY ( 4 + I )  = CPOLY ( I1 - I )
            CPOLY ( I1 - I ) = ISWAP
            IF ( NMAE .NE. 0) THEN
C   3-3 INVERSION DU SENS DE ROTATION SUR LES SOMMETS(NOEUDS FRONTIERES)
               ISWAP = CPOLY ( I2 + I )
               CPOLY ( I2 + I )  = CPOLY ( I3 - I )
               CPOLY ( I3 - I )  = ISWAP
            END IF
    1    CONTINUE
C   3-4 INVERSION DES MOTS A SUIVRE CAS DES ARETES
         IF ( NMAE .NE. 0) THEN
            NFIN = ( INC - 1 ) / 2
            DO 2 I = 1 , NFIN
               ISWAP = CPOLY ( I1 + I )
               CPOLY ( I1 + I )  = CPOLY ( I2 - I )
               CPOLY ( I2 - I )  = ISWAP
    2       CONTINUE
         END IF
      END IF
C 4- VERIFICATION QU'IL Y A DES MOTS A SUIVRE SIGNIFICATIFS (NON NULS)
      IF ( NMAE .NE. 0) THEN
         ISOM = 0
         I1  = 6 + INC
         I2  = 4 + INC + NMAE
         DO 3 I = I1 , I2
            ISOM = ISOM + CPOLY( I )
    3    CONTINUE
         IF ( ISOM .EQ. 0) CPOLY( 2 ) = 0
      END IF
      END
