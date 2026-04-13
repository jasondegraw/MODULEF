      SUBROUTINE CALPOT(COOR,XX,YY,NNO,NONO,NCGE,SOLU,VAL)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU POTENTIEL EN D'UN POINT VISE ( 3D EN PROJECTION )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      COOR  : COORDONNEES DES POINTS DE LA FACETTE
C      XX,YY : COORDONNEES D'UN POINTS VISE ( LE POINT SE TROUVE DANS
C              UN ESPACE TRIDIM EN PROJECTION SUR UN PLAN ORTHOGONAL
C              A L'AXE DES Z )
C      NNO   : NOMBRE DE NOEUDS
C      NONO  : NUMERO DES NOEUDS
C      SOL   : SOLUTION GLOBALE DU PROBLEME
C  SORTIE :
C  ------
C      VAL   : POTENTIEL EN (XX,YY)
C =====================================================================
C PROGRAMMEUR :  PL.GEORGE   A. GOLGOLAB   INRIA AOUT-1987
C =====================================================================
C
      DIMENSION COOR(3,*),NONO(*),SOLU(*),XXX(50),YYY(50),ZZZ(50)
     + ,SOL(50),COORP(2,3),ALPHA(3)
      REAL MAT(3,3)
C
  100 FORMAT(' %% ERREUR CALPOT : IMPOSSIBLE DE TROUVER LA POSITION')
      IMPRIM = IINFO('I')
      CALL RANPQ3 (NCGE,NNO,NONO,NNO,NONO,COOR,SOLU,XXX,YYY,ZZZ,
     +             SOL,NP1)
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
      CALL BIP(1)
      WRITE(IMPRIM,100)
      RETURN
   12 CONTINUE
C     ---  IELEM EST SELECTIONNE :
      IELEM = NB
      SOL(1) = SOL( ( IELEM - 1 ) * 3 + 1 )
      SOL(2) = SOL( ( IELEM - 1 ) * 3 + 2 )
      SOL(3) = SOL( ( IELEM - 1 ) * 3 + 3 )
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
      SOL(4) = XX
      SOL(5) = YY
      SOL(6) = 1.
      EPS = .00001
      CALL SOLS20(MAT,3,SOL(4),ALPHA(1),IER,EPS)
C     ---   VALEUR VOISINE TROUVEE ( DE FAIT LA SOLUTION ) :
      VAL = ALPHA(1) * SOL(1) + ALPHA(2) * SOL(2) + ALPHA(3) * SOL(3)
      END
