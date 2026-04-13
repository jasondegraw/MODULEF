      SUBROUTINE ES2N2D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     &                   X,Y,SURM,LSURM,SURF,SIG0,LSURF,ARET,LARET,
     &                   NDSDE,NOREF,NDSM,NOPTIO,TEMPER,TRAV,LTRAV,
     &                   BE,LVECT,INDICE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C    ---    INTERPOLATION LAGRANGE DEGRE 2 SURF UN TRIANGLE DROIT
C    PARAMETRE : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C    ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A PERRONNET  PL GEORGE  .INRIA.
C                    P. PATE                SIMULOG 1992
C  ....................................................................
      REAL X(*),Y(*),TRAV(LTRAV)
      DOUBLE PRECISION SURF(NDSM,2,*),BE(LVECT,NDSM,*),ARET(NDSM,2,*),
     &                 SURM(9,LVECT),TEMPER(LVECT,NDSM,*),
     &                 SIG0(NDSM,3,*)
      INTEGER INDICE(4,4)
      DIMENSION NOREF(*),NOTELF(LVECT,*),NOTELM(LVECT,*)
      COMMON/PAQUET/IPAQUE
C
      IPAQUE = 1
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  = 12*NBREMO*NDSM*LVECT
      NSTOC   = -1
      IF (NOCAL .LE. 1) THEN 
         NINDI  = 3
         LSURF  = 6*NBREMO*NDSM
         IF ( NOPTIO .GE. 3 ) LSURF = LSURF + 9*NBREMO * NDSM
         LSURM  = 0 
         IF ( NOPTIO .EQ. 2  .OR. NOPTIO .EQ. 3 ) LSURM = 9*NBREMO
         LARET  = 6*NBREMO*NDSM
         LTRAV = (27 * NBREMO + 6) * LVECT
         RETURN
      ENDIF
C
      IYAR = 3*NBREMO*LVECT + 1
      IDELTA = 6*NBREMO*LVECT + 1
      IES =  IDELTA + NBREMO*LVECT 
      IE =  IES + 6*NBREMO*LVECT  
      IALF = IES + 6*NBREMO*LVECT  
      IXX =  IALF + 3*NBREMO*LVECT 
      IYY = IXX + 3*LVECT
      IDELT1 = IYY + 3*LVECT
      IDELT2 = IDELT1 + NBREMO*LVECT
      IA = IDELT1 + 2*NBREMO*LVECT
C      
      CALL ES2P2X(NOTELM,NOTELF,X,Y,SURM,LSURM,SURF,SIG0,LSURF,
     &            ARET,LARET,NDSDE,NOREF,NDSM,NOPTIO,TEMPER,BE,LVECT,
     &            TRAV,TRAV(IYAR),TRAV(IDELTA),TRAV(IES),TRAV(IE),
     &            TRAV(IALF),TRAV(IXX),TRAV(IYY),
     &            TRAV(IDELT1),TRAV(IDELT2),TRAV(IA))

C 
      INDICE(3,1) = LVECT
      INDICE(3,2) = NDSM
      INDICE(3,3) = 12
      INDICE(3,4) = 3
C
      END
