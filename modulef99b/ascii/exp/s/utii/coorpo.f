      SUBROUTINE COORPO (NPO,NPOI,GEO6,COORP)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : EXTRAIRE LES COORDONNEES DE POINTS DE NUMEROS DONNES  (3D)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE:
C ------
C     NPO  : NOMBRE DE POINTS
C     NPOI : NUMEROS GLOBAUX DES POINTS
C     GEO6 : V. SD GEOM
C SORTIE:
C ------
C     COORP: COORDONNEES DES POINTS NPOI()
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C AUTEUR : ARDESHIR GOLGOLAB  INRIA AOUT-1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION NPOI(NPO),GEO6(3,*),COORP(3,NPO)
C
      DO 1 I=1,NPO
         DO 2 J=1,3
            COORP(J,I) = GEO6(J,NPOI(I))
    2    CONTINUE
    1 CONTINUE
      END
