      SUBROUTINE COPOSH( NPO,COORP,NDIM,SHRINK )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NOUVELLES COORDONNEES D'UNE FACETTE APRES UN SHRINK
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE:
C  ------
C      NPO   : NOMBRE DE POINTS
C      COORP : COORDONNEES DES POINTS
C      NDIM  : DIMENSION DE L'ESPACE
C      SHRINK = COEFFICIEN DE SHRINK ( <1 )
C  SORTIE :
C  ------
C      COORP : NOUVELLES COORDONNEES APRES SHRINK
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :  ARDESHIR GOLGOLAB  INRIA AOUT-1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      REAL COORP(NDIM,NPO)
C
      XG = 0.
      YG = 0.
      ZG = 0.
C ---- CENTRE DE GRAVITE DE LA FACETTE
      DO 1 I = 1 ,NPO
         XG = XG + COORP(1,I)
         YG = YG + COORP(2,I)
         IF ( NDIM .EQ. 3 ) ZG = ZG + COORP(3,I)
1     CONTINUE
      XG = XG/FLOAT(NPO)
      YG = YG/FLOAT(NPO)
      IF (NDIM .EQ. 3) ZG = ZG/FLOAT(NPO)
C ---- NOUVELLES COORDONNES
      DO 2 I= 1 , NPO
         COORP(1,I) = XG + SHRINK*( COORP(1,I) - XG )
         COORP(2,I) = YG + SHRINK*( COORP(2,I) - YG )
         IF ( NDIM .EQ. 3 ) COORP(3,I) = ZG + SHRINK*( COORP(3,I) - ZG )
2     CONTINUE
      END
