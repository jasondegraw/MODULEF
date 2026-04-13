      SUBROUTINE PC3R1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VO1F,LVO1F,VOLM,LVOLM,NDSM,NOPTIO,ICNTR1,
     +                  CNTR2,CNTR3)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. PC3R1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE PIEZOELECTRIQUE
C          DES CONTRAINTES AU BARYCENTRE DE L'ELEMENT
C          PENTAEDRE R1 DROIT
C          1 CAS EST ENVISAGE  : CONTRAINTES ELASTIQUES
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : 1   REPERE X,Y,Z
C                                101 REPERE X,Y,Z AVEC PERTES
C                                2   AUTRE REPERE
C                                102 AUTRE REPERE AVEC PERTES
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOLM    : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES (CE,E,EPS)
C   LVOLM   : SA LONGUEUR
C   VO1F    : TABLEAU DES CONTRAINTES INITIALES
C             INUTILISE POUR LE MOMENT
C   LVO1F   : SA LONGUEUR
C             INUTILISEE POUR LE MOMENT
C   NDSM    : NOMBRE DE CAS DE CHARGE
C   NOPTIO  : DESCRIPTION DU CAS ENVISAGE
C             0  : CONTRAINTES ELASTIQUES SEULEMENT
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE . ( -1 NON SYMETRIQUE   )
C   ICNTR1  : TABLEAU DESCRIPTIF DES TABLEAUX CNTR2 ET CNTR3
C   CNTR2   : LES COORDONNEES DU BARYCENTRE
C   CNTR3   : MATRICE ELEMENTAIRE DES CONTRAINTES
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  : TECHSONIC           TEL : 93 74 94 71
C D'APRES        EC3P1D
C ...................................................................
      PARAMETER (NOEUDS=6, NCONTS=9)
      DOUBLE PRECISION CNTR3,VOLM,VO1F,DELTA,DP,DFINV,
     +                 DFIDP,S,DF
      DOUBLE PRECISION C(9,9,2),D(9,24),CD(9,24,2)
      INTEGER EXNOT
      DIMENSION CNTR3(*),X(*),Y(*),Z(*),VOLM(*),VO1F(NDSM,*),NOTEL(*)
      DIMENSION DP(3,6),ICNTR1(10),CNTR2(4),IEEE(9)

C--NXR  :  UTILISE DANS PR3R1D (DONNEES AUX POINTS D'INTEGRATIONS)
C--ICI  :  DELTA(JACOBIEN),DF(MAT JACOBIENNE),DFINV(SON INVERSE)
C--        ET DFIDP(*D) SONT LES VALEURS AU CENTRE
      COMMON/THELA0/INDICM,INDICR,INDICF,INDICC,
     +              NXR(228),DELTA,DF(9),DFINV(3,3),
     +              DFIDP(3,6),NXZ(719)

      DATA DP/ -.5D0, -.5D0, -.333333333333333D0, .5D0, 0.D0,
     +         -.333333333333333D0, 0.D0, .5D0, -.333333333333333D0,
     +         -.5D0, -.5D0, .333333333333333D0, .5D0, 0.D0,
     +          .333333333333333D0, 0.D0, .5D0, .333333333333333D0/
      DATA IEEE/1,2,3,5,6,4,7,8,9/
      SAVE EXNOT
C
C---MATRICE NON SYMETRIQUE
      NSTOC = -1
C
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
C  LES TABLEAUX ICNTR1, CNTR2, CNTR3 ONT EN REALITE LA
C  MEME ADRESSE. ON COMMENCE DONC LEUR REMPLISSAGE EN 3 POINTEURS
C  DIFFERENTS DANS LE PROGRAMME D'APPEL ELCNTR.
C  ICNTR1 : TABLEAU DE 10 ENTIERS, POINTEUR IADCN1 = 1
C  CNTR2  : TABLEAU DE 3 REELS SP, POINTEUR IADCN2 = 11
C  CNTR3  : TABLEAU DE REELS DP, POINTEUR IADCN3 = 15
C  NMMAST EST LA TAILLE TOTALE DES 3 TABLEAUX EN NB DE MOTS
C
 
      IF (NOCAL.LE.1) THEN
C---INITIALISATIONS
        NINDI = 1
        EXNOT = NOTEL(1)
        NMMAST = 14+NBREMO*(NCONTS*4*NOEUDS)*(INT(EXNOT/100)+1)
        LVOLM  = 45*NBREMO*(INT(EXNOT/100)+1)
        RETURN
      END IF

      NXIM   = INT ( EXNOT /100 ) + 1
      NMMAST = 14 + NBREMO * (  NCONTS * 4 * NOEUDS ) * NXIM
      NNN    = 4 * NCONTS * NOEUDS * NXIM 
      NNN2   = NNN / 2

C
C  CALCUL DU DETERMINANT
C
      DF(1)  = 0.5D0* ( X(2)-X(1) + X(5)-X(4))
      DF(2)  = 0.5D0* ( X(3)-X(1) + X(6)-X(4))
      DF(3)  = ( X(4)-X(1) + X(5)-X(2) + X(6)-X(3))/ 3.D0
      DF(4)  = 0.5D0* ( Y(2)-Y(1) + Y(5)-Y(4))
      DF(5)  = 0.5D0* ( Y(3)-Y(1) + Y(6)-Y(4))
      DF(6)  = ( Y(4)-Y(1) + Y(5)-Y(2) + Y(6)-Y(3))/ 3.D0
      DF(7)  = 0.5D0* ( Z(2)-Z(1) + Z(5)-Z(4))
      DF(8)  = 0.5D0* ( Z(3)-Z(1) + Z(6)-Z(4))
      DF(9)  = ( Z(4)-Z(1) + Z(5)-Z(2) + Z(6)-Z(3))/ 3.D0
C
      DELTA = DF(1) * ( DF(5)*DF(9) - DF(6)*DF(8))
     +       -DF(2) * ( DF(4)*DF(9) - DF(6)*DF(7))
     +       +DF(3) * ( DF(4)*DF(8) - DF(5)*DF(7))
C
C  CALCUL DE L INVERSE DE DF
C
      DFINV(1,1) = DF(5)*DF(9) - DF(8)*DF(6)
      DFINV(1,2) = DF(7)*DF(6) - DF(4)*DF(9)
      DFINV(1,3) = DF(4)*DF(8) - DF(7)*DF(5)
      DFINV(2,1) = DF(8)*DF(3) - DF(2)*DF(9)
      DFINV(2,2) = DF(1)*DF(9) - DF(7)*DF(3)
      DFINV(2,3) = DF(7)*DF(2) - DF(1)*DF(8)
      DFINV(3,1) = DF(2)*DF(6) - DF(5)*DF(3)
      DFINV(3,2) = DF(4)*DF(3) - DF(1)*DF(6)
      DFINV(3,3) = DF(1)*DF(5) - DF(4)*DF(2)
C
C  CALCUL DE DFINV*DP
C
      DO 7 I=1,3
         DO 7 J=1,NOEUDS
            S = 0.D0
            DO 6 L=1,3
               S = S + DFINV(I,L) * DP(L,J)
    6       CONTINUE
         DFIDP(I,J) = S
    7 CONTINUE
C
C  INITIALISATION A ZERO DE LA MATRICE CNTR3
C
       CALL AZEROD(1,1,NNN,CNTR3)
C
C  DEFINITION DES TABLEAUX 2 ET 3
C
      ICNTR1( 1) = 1
      ICNTR1( 2) = 10
      ICNTR1( 3) = 14
      ICNTR1( 4) = 2
      ICNTR1( 5) = 3
      ICNTR1( 6) = 1
      ICNTR1( 7) = NTYTA
      ICNTR1( 8) = NCONTS
      ICNTR1( 9) = 4*NOEUDS
      ICNTR1(10) = NOPTIO
C
      CNTR2(1) = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6))/6.
      CNTR2(2) = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6))/6.
      CNTR2(3) = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6))/6.
C
C  MATRICE GENERALISEE D'ELASTICITE EN TENANT COMPTE
C  DE LA PIEZO
      CALL PDONVO(VOLM,C(1,1,1),NOTEL(1))
      NIN3 = 1
      IF (NOTEL(1).EQ.101) THEN
         CALL PDONVO(VOLM(12),C(1,1,2),NOTEL(1))
         NIN3 = 2
      ELSE IF (NOTEL(1).EQ.102) THEN
         CALL PDONVO(VOLM(46),C(1,1,2),NOTEL(1))
         NIN3 = 2
      END IF
C
C  MATRICE DES GRADIENTS DES FONCTIONS DE FORME
C  DANS LA BASE (U1,...,U6,V1,..,V6,W1,..,W6,PHII I=1,6)
C
      CALL AZEROD(9,24,1,D)
       DO 8 J=1,6
          D(1,J)    = DFIDP(1,J)
          D(2,J+6)  = DFIDP(2,J)
          D(3,J+12) = DFIDP(3,J)
          D(4,J+6)  = DFIDP(3,J)
          D(4,J+12) = DFIDP(2,J)
          D(5,J)    = DFIDP(3,J)
          D(5,J+12) = DFIDP(1,J)
          D(6,J)    = DFIDP(2,J)
          D(6,J+6)  = DFIDP(1,J)
          D(7,J+18) = DFIDP(1,J)
          D(8,J+18) = DFIDP(2,J)
          D(9,J+18) = DFIDP(3,J)
 8     CONTINUE 
C   PRODUIT DES MATRICES C ET D
       DO 20 IND3 = 1,NIN3
          CALL AB0D(9,9,24,C(1,1,IND3),D,CD(1,1,IND3))
 20    CONTINUE
C
C  STOCKAGE DE LA MATRICE NON SYMETRIQUE DANS CNTR3
C  ET REORGANISATION DANS LA BASE (UI,VI,WI,PHII) I=1,4
C
      KK = 0
      DO 11 J=1,NOEUDS
         DO 10 JDL=1,4
            J0 = (JDL-1)*NOEUDS + J
            DO 9 ICNT=1,NCONTS
                  KK = KK + 1
                  DO 21 IND3 = 1,NIN3
                     KK1 = KK + NNN2*(IND3-1)  
                     CNTR3(KK1) =CD(IEEE(ICNT),J0,IND3)/DELTA
 21               CONTINUE 
 9          CONTINUE
 10      CONTINUE
 11   CONTINUE 

      RETURN
      END

