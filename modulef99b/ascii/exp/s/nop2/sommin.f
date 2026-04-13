      SUBROUTINE SOMMIN(X,Y,I,NS6,NS7,COORD,DISMIN,NSMIN)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     RECHERCHE DU PLUS PROCHE SOMMET VOISIN DU I-EME
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C   NS6   : PREMIER SOMMET
C   NS7   : DERNIER SOMMET
C   COORD : TABLEAU DES COORDONNEES DES SOMMETS
C  OUT :
C  ---
C   DISMIN : CARRE DE LA DISTANCE MINIMALE
C   NSMIN  : NUMERO DU SOMMET LE PLUS PROCHE
C ...................................................................
      DIMENSION COORD(*)
C
      NS5 = NS6
      IF ( I .EQ. NS6 ) NS5 = NS6 + 1
      DISMIN = ( X-COORD(2*NS5-1) ) * ( X-COORD(2*NS5-1) )
     +       + ( Y-COORD(2*NS5)   ) * ( Y-COORD(2*NS5)   )
      NSMIN = NS5
      DO 2 I1=NS6,NS7
         IF ( I1 .EQ. I ) GO TO 2
         I2 = 2 * I1
         D = ( X-COORD(I2-1) ) * ( X-COORD(I2-1) )
     +     + ( Y-COORD(I2)   ) * ( Y-COORD(I2)   )
         IF ( DISMIN - D ) 2,2,1
    1    DISMIN = D
         NSMIN = I1
    2 CONTINUE
      END
