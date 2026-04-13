      SUBROUTINE ER2N2D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,NDSDE,TRAV,LTRAV,AE,LVECT,INDICE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C    ---   INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A PERRONNET  PL GEORGE  . INRIA .
C                    P. PATE                SIMULOG 1992
C  ....................................................................
      REAL X(LVECT,*),Y(LVECT,*),TRAV(LTRAV)
      DOUBLE PRECISION SUR(6,LVECT),AE(LVECT,*)
      INTEGER NOTEL(LVECT,*)
      DIMENSION IJT(12),INDICE(4,4)
      COMMON/PAQUET/IPAQUE
C
      DATA IJT/ 1, 3, 5, 7, 9, 11, 2, 4, 6, 8, 10, 12/
C
      IPAQUE = 1
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 78 * NBREMO * LVECT
      NSTOC  = 1
      IF (NOCAL .LE. 1) THEN
         NINDI = 2
         LSUR  = 6 * NBREMO
         LTRAV = (23 * NBREMO + 2) * LVECT
         RETURN
      ENDIF
C
      IYAR = 3*NBREMO*LVECT + 1
      IDELTA = 6*NBREMO*LVECT + 1
      IES = 7*NBREMO*LVECT + 1
      IE = IES + 6*NBREMO*LVECT
      IXX = IE + 6*NBREMO*LVECT
      IYY = IXX + LVECT 
      IFDEDF = IYY + LVECT
      LLSUR =LSUR/NBREMO
      CALL ER2P2X(NOTEL,X,Y,SUR,LLSUR,NDSDE,AE,LVECT,IJT,TRAV,
     &      TRAV(IYAR),TRAV(IDELTA),TRAV(IES),TRAV(IE),
     &      TRAV(IXX),TRAV(IYY),TRAV(IFDEDF))
C
      INDICE(2,1) = LVECT
      INDICE(2,2) = 78
      INDICE(2,4) = 2
C
      END

