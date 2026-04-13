         SUBROUTINE EM2P1V(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                     SUR,LSUR,NDSDE,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE VISCOELASTIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : NADIA LABED PARIS 6 1992
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),X21,Y21,X31,Y31,X32,Y32,
     +                 DELTA,BETA,BETA2
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,X31,Y21,Y31,X32,Y32,DELTA,
     +              NWW(1006)
C
      PRINT *,'MATRICE DE MASSE NON PROGRAMMEE !!!'
      END
