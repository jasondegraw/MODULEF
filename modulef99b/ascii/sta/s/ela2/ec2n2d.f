      SUBROUTINE EC2N2D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SURM,LSURM,SURF,LSURF,NOPTIO,NDSM,
     +                  TRAV,LTRAV,NSIGMA,SIGMA,DSIGMA,LVECT,INDICE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ---    AU BARYCENTRE DE CHAQUE TRIANGLE ( NOTEL = 1, 2, -1, -2 )
C          AUX 3 SOMMETS DE CHAQUE TRIANGLE ( NOTEL = 3, 4, -3, -4 )
C          INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE DROIT
C   PARAMETRES : VOIR BROCHURE 95
C   ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :     A.PERRONNET . LAN189 . PL GEORGE . INRIA .
C                    S.DINARI    . INRIA .
C                    P. PATE                SIMULOG 1992
C  ....................................................................
      INTEGER NOTELM(LVECT,*),NOTELF(LVECT,*),NSIGMA(LVECT,*)
      REAL X(LVECT,*),Y(LVECT,*),TRAV(LTRAV),SIGMA(LVECT,*),
     &     DSIGMA(LVECT,*)
      DOUBLE PRECISION SURM(*),SURF(*)
      DIMENSION IJT(12),INDICE(4,4)
      COMMON/PAQUET/IPAQUE
      DATA IJT/ 1, 3, 5, 7, 9, 11, 2, 4, 6, 8, 10, 12/
C
C
      IPAQUE = 1
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
C
      I = 1      
      NOTELA = IABS(NOTELM(1,1))
      NOTELA = MOD(NOTELA,20)
      IF (NOTELA .GE. 3) I = 3
C
      NMMAST = (10 + 2*I + 36*I*NBREMO) * LVECT
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 2) 
     &                   NMMAST = NMMAST + 18*I*NBREMO*LVECT
      IF (NOPTIO .GE. 3) NMMAST = NMMAST + 3*I*NDSM*NBREMO*LVECT
      NSTOC  = -1
C
      IF (NOCAL .LE. 1) THEN
         NINDI = 2
         LSURM  = 6*NBREMO
C         LSURF  = 12 * NDSM
         LSURF = 0
         IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 2) 
     &                      LSURM = LSURM + 3*NBREMO
         IF (NOPTIO .GE. 3) LSURF = LSURF + 3*I*NDSM*NBREMO
         LTRAV = (57 * NBREMO + 6) * LVECT
         RETURN
      ENDIF
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES
C     -- PREMIERE PARTIE DU TABLEAU
      DO 10 LV = 1, LVECT
         NSIGMA(LV,1) = 1
         NSIGMA(LV,2) = 10
         NSIGMA(LV,3) = 10 + 2*I
         NSIGMA(LV,4) = 2
         NSIGMA(LV,5) = 2
         NSIGMA(LV,6) = I
         NSIGMA(LV,7) = NTYTA
         NSIGMA(LV,8) = 3 
         NSIGMA(LV,9) = 12
         NSIGMA(LV,10)= NOPTIO
 10      CONTINUE
C
      L1 = NBREMO*LVECT
      IYAR = 3*L1 + 1
      IDELTA = 6*L1 + 1
      IES = 7*L1 + 1
      IE = IES + 6*L1
      IALF = IE + 6*L1
      IDFINV = IALF + 3*L1
      IS = IDFINV + 4*L1
      IDFIDP = IS + L1
      IEDFP = IDFIDP + 12*L1
      IXX =  IEDFP + 18*L1 
      IYY = IXX + 3*LVECT 
C
      CALL EC2P2X(NOTELM,NOTELF,X,Y,SURM,LSURM/NBREMO,SURF,LSURF/NBREMO,
     &      NDSDE,NOPTIO,NDSM,NOTELA,SIGMA(1,11),DSIGMA(1,11+2*I),LVECT,
     &      IJT,TRAV,TRAV(IYAR),TRAV(IDELTA),TRAV(IES),TRAV(IE),
     &      TRAV(IALF),TRAV(IDFINV),TRAV(IS),
     &      TRAV(IDFIDP),TRAV(IEDFP),TRAV(IXX),TRAV(IYY))
C
      INDICE(4,1) = LVECT
      INDICE(4,2) = NMMAST
      INDICE(4,4) = 2
C
      END
