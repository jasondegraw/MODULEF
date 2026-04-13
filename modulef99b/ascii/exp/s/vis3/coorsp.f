      SUBROUTINE COORSP(COOR,NPO,XX,YY,NCGE,COOR3D,MATSP,ITEST)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CORRDONNEES DANS UN ESPACE 3D D'UN POINT VISE
C        DANS UN MASQUE 2D ( 3D EN PROJECTION )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      COOR  : COORDONNEES DES POINTS DE LA FACETTE PROJETE SUR LE
C              MASQUE . COOR(3,*) CONTIENT LA DISTANCE REELLE.
C      NPO   : NOMBRE DE POINTS
C      XX,YY : COORDONNEES D'UN POINTS VISE ( LE POINT SE TROUVE DANS
C              UN ESPACE TRIDIM EN PROJECTION SUR UN PLAN ORTHOGONAL
C              A L'AXE DES Z )
C      MATSP : MATRICE DE CHANGEMENT DE REPERE
C      ITEST = 0 SI CA NE VA PAS
C  SORTIE :
C  ------
C     COOR3D   : COORDONNEES 3D
C =====================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB   INRIA SEPT-1987
C =====================================================================
C
      DIMENSION COOR(3,*),XXX(50),YYY(50),ZZZ(50),COOR3D(4)
     + ,SOL(50),COORP(2,3),ALPHA(3),NONO(20),SOLU(20)
      REAL MAT(3,3),MATSP(4,4)
C
 100  FORMAT(' %% ERREUR COORSP : IMPOSSIBLE DE TROUVER LA POSITION')
      DATA SOLU/20*0/
      DATA NONO/20*1/
C --- INITIALISATION
C      IMPRIM = IINFO('I')
      COOR3D(4) = 1.
C
      CALL RANPQ3 (NCGE,NPO,NONO,NPO,NONO,COOR,SOLU,XXX,YYY,ZZZ,
     +             SOL,NP1)
      IAD = 3
      ITEST = 1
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
      ITEST = 0
      RETURN
   12 CONTINUE
C     ---  IELEM EST SELECTIONNE :
      IELEM = NB
      SOL(1) = ZZZ( ( IELEM - 1 ) * 3 + 1 )
      SOL(2) = ZZZ( ( IELEM - 1 ) * 3 + 2 )
      SOL(3) = ZZZ( ( IELEM - 1 ) * 3 + 3 )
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
      ZZ = ALPHA(1) * SOL(1) + ALPHA(2) * SOL(2) + ALPHA(3) * SOL(3)
C
      COOR3D(1) = XX * ABS(ZZ)
      COOR3D(2) = YY * ABS(ZZ)
      COOR3D(3) = ZZ
C     --- CHANGEMENT DE REPERE
      CALL TRSFO1(COOR3D,MATSP)
      END
