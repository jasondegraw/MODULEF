      SUBROUTINE EM2N2D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                     SUR,LSUR,NDSDE,TRAV,LTRAV,AE,LVECT,INDICE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A PERRONNET  PL GEORGE  .INRIA.
C                    P. PATE                SIMULOG 1992
C  ....................................................................
      REAL X(LVECT,*),Y(LVECT,*),TRAV(LTRAV)
      DOUBLE PRECISION SUR(LVECT),AE(LVECT,*)
      INTEGER NOTEL(LVECT,*),INDICE(4,4)
      COMMON/PAQUET/IPAQUE
C
      IPAQUE = 1
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 78 * NBREMO * LVECT
      NSTOC    = 1
      IF (NOCAL .LE. 1) THEN
         NINDI    = 2
         LSUR     = NBREMO
         LTRAV = (7*NBREMO + 2) * LVECT
         RETURN
      ENDIF
C
      L2 = NBREMO*LVECT
      IYAR = 3*L2 + 1
      IDELTA = 6*L2 + 1
      IXX =  7*L2 + 1
      IYY = IXX + LVECT 
      CALL EM2P2X(NOTEL,X,Y,SUR,LSUR,NDSDE,AE,LVECT,TRAV,TRAV(IYAR),
     &      TRAV(IDELTA),TRAV(IXX),TRAV(IYY))
C
      INDICE(1,1) = LVECT
      INDICE(1,2) = 78
      INDICE(1,4) = 2
C
      END
