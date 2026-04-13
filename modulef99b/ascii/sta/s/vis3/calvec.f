      SUBROUTINE CALVEC(COOR,XX,YY,NNO,NONO,NPO,NOPO,NCGE,SOLU,VECT,
     +              NDIM)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU VECTEUR VITESSE EN UN POINT VISE (3D EN PROJECTION)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      COOR  : COORDONNEES DES POINTS DE LA FACETTE
C      XX,YY : COORDONNEES D'UN POINT VISE ( LE POINT SE TROUVE DANS
C              UN ESPACE TRIDIM EN PROJECTION SUR UN PLAN ORTHOGONAL
C              A L'AXE DES Z )
C      NNO   : NOMBRE DE NOEUDS
C      NONO  : NUMERO DES NOEUDS
C      SOLU  : SOLUTION GLOBALE DU PROBLEME
C      NDIM  : DIMENSION DE L 'ESPACE
C  SORTIE :
C  ------
C      VECT  : POTENTIEL EN (XX,YY)
C =====================================================================
C PROGRAMMEUR :  PL.GEORGE   A. GOLGOLAB   INRIA AOUT-1987
C =====================================================================
C
      DIMENSION COOR(NDIM,*),NONO(*),SOLU(NDIM,*),XXX(50),YYY(50)
     + ,ZZZ(50),SOL(3,50),COORP(2,3),ALPHA(3),VECT(NDIM),SEC(3),NOPO(*)
      REAL MAT(3,3)
C
      CALL RAPQ3V (NCGE,NNO,NONO,NPO,NOPO,COOR,SOLU,XXX,YYY,ZZZ,
     +             SOL,NP1,NDIM)
      IAD = 3
      DO 9 NB=1,NP1
C        ---   RECHERCHE PLUS FINE :
         COORP(1,1) = XXX( ( NB - 1 ) * IAD + 1 )
         COORP(1,2) = XXX( ( NB - 1 ) * IAD + 2 )
         COORP(1,3) = XXX( ( NB - 1 ) * IAD + 3 )
         COORP(2,1) = YYY( ( NB - 1 ) * IAD + 1 )
         COORP(2,2) = YYY( ( NB - 1 ) * IAD + 2 )
         COORP(2,3) = YYY( ( NB - 1 ) * IAD + 3 )
         CALL POSINT(XX,YY,2,3,COORP,ITEST)
         IF ( ITEST .EQ. 1 ) GO TO 12
    9 CONTINUE
CCC       ON FIXE NB  + 1 
      NB = 1
   12 CONTINUE
C     ---  IELEM EST SELECTIONNE :
      DO 2 I = 1 , 3
         IELEM = NB
       DO 2 J = 1 , NDIM
          SOL(I,J) = SOL( I , ( IELEM - 1 ) * 3 + J )
    2 CONTINUE
C     ---   POSITION DE XX,YY PAR RAPPORT A XXX :
      MAT(1,1) = XXX( ( IELEM - 1 ) * 3 + 1 )
      MAT(1,2) = XXX( ( IELEM - 1 ) * 3 + 2 )
      MAT(1,3) = XXX( ( IELEM - 1 ) * 3 + 3 )
      MAT(2,1) = YYY( ( IELEM - 1 ) * 3 + 1 )
      MAT(2,2) = YYY( ( IELEM - 1 ) * 3 + 2 )
      MAT(2,3) = YYY( ( IELEM - 1 ) * 3 + 3 )
      MAT(3,1) = 1.
      MAT(3,2) = 1.
      MAT(3,3) = 1.
      SEC(1) = XX
      SEC(2) = YY
      SEC(3) = 1.
      EPS = .00001
      CALL SOLS20(MAT,3,SEC,ALPHA(1),IER,EPS)
C     ---   VALEUR VOISINE TROUVEE ( DE FAIT LA SOLUTION ) :
      DO 3 I = 1 , NDIM
         VECT(I) = ALPHA(1)*SOL(I,1) + ALPHA(2)*SOL(I,2) +
     +             ALPHA(3)*SOL(I,3)
    3 CONTINUE
      END
