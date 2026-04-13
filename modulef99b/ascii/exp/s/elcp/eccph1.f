      SUBROUTINE ECCPH1(M,DM,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  Z,SURM,LSURM,NFPOBA,LCPT,NSIGMA,SIGMA,DSIGMA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU TABLEAU DES CONTRAINTES POUR L ELEMENT DE PLAQUE TRIAC
C ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C -------------------
C NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 ENSUITE
C NOTEL  : OPTION DE TRAITEMENT DE L ELEMENT > 0 ISOTROPE
C                                            < 0 ANISOTROPE
C NMMAST : NOMBRE DE MOTS DU TABLEAU
C NTYTA  : TYPE DU TABLEAU
C NINDI  : NOMBRE D INDICE
C NSTOC  : CODE DE STOCKAGE (-1 NON SYMETRIQUE )
C X,Y,Z  : COORDONNEES DES POINTS DE L ELEMENT
C  SURM  : CAS ISOTROPE: SURM(1)=MODULE DE YOUNG
C                        SURM(2)=COEFFICIENT DE POISSON
C                        SURM(3)=EPAISSEUR
C                        SURM(4)=0 CONTRAINTES GLOBALES
C                        SURM(4)=1 CONTRAINTES LOCALES
C          CAS ANISOTROPE: PAS ENCORE PROGRAMME
C  LSURM : NBRE DE MOTS DU TABLEAU SURM
C PARAMETRES RESULTATS :
C --------------------
C NSIGMA : TABLEAU DESCRIPTIF DE SIGMAE ET DSIGMA  . TYPE ENTIER .
C SIGMA  : COORDONNEES DU BARYCENTRE               .       REEL  .
C DSIGMA : LE TABLEAU DES CONTRAINTES              .       D.P.  .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. FAYOLLE               INRIA   1986
C  .....................................................................
      DOUBLE PRECISION SURM(*),DSIGMA(162),DM(*)
      DIMENSION M(*),NSIGMA(10),SIGMA(4),X(*),Y(*),Z(*),NOTEL(*)
      DATA IA2P3D/0/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      N2P3D  = ICHAR4('2P3D')
      NMMAST = 14+162*NBREMO
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 1
      LSURM  = 4*NBREMO
      RETURN
C
    2 IF(LCPT-1) 3,3,4
    3 CALL FINDEL(M,NTYTA,N2P3D,IA2P3D,NFPOBA)
      GOTO 5
    4 CALL FINDIA(N2P3D,IA2P3D)
      IF( IA2P3D .LE. 0 ) GO TO 3
    5 NP   = 3
      IA1 = IA2P3D + 2  + 360*NBREMO
      NOPTIO = 0
      NBPCC  = 1
C  ----  LE PREMIER TABLEAU  ----
      NSIGMA(1) = 1
      NSIGMA(2) = 10
      NSIGMA(3) = 10 + 3*NBPCC + 1
      NSIGMA(4) = 2
      NSIGMA(5) = 3
      NSIGMA(6) = NBPCC
      NSIGMA(7) = NTYTA
      NSIGMA(8) = 6
      NSIGMA(9) = 27
      NSIGMA(10)= NOPTIO
C
C   CALCUL DES TABLEAUX SIGMA ET DSIGMA DE L ELEMENT
C
      CALL ECCPHX(NP,SURM,M(IA1),X,Y,Z,SIGMA,DSIGMA)
      END
