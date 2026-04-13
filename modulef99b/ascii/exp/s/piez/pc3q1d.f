      SUBROUTINE PC3Q1D(NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,Z,VOLM,LVOLM,NDSM,NOPTIO,
     +                  ICNTR1,CNTR2,CNTR3)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C S.P. PC3Q1D : CALCUL DES CONTRAINTES ELEMENTAIRES POUR L' HEXAPQ1D
C -----------   AU BARYCENTRE DE L ELEMENT
C               1 CAS EST PREVU : CONTRAINTES ELASTIQUES
C PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ECXDOC
C ----------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   VOLM    : TABLEAU DES DONNEES VOLUMIQUES ( EIJ ET ALPHA)
C   LVOLM   : SA LONGUEUR
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : TECHSONIC  1994   TEL : 93 74 94 71 
C ...................................................................
      
      PARAMETER (NOEUDS=8, NCONTS = 9)
      DOUBLE PRECISION CNTR3,VOLM,DELTA,DP,DFINV,
     +                 DFIDP,DF,F1,F2,F3,C,D,CD
      INTEGER EXNOT,IEEE(9)
      DIMENSION CNTR3(*),X(*),Y(*),Z(*),VOLM(*),
     +    NOTELF(*),DP(3,8),ICNTR1(10),CNTR2(*),C(9,9,2),D(9,32),
     +              CD(9,32,2)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,F1(9),F2(9),F3(9),
     +              DFINV(3,3),DFIDP(3,8),DF(3,3),NXX(882)
      DATA DP / -.25D0, -.25D0, -.25D0, .25D0, -.25D0, -.25D0,
     +           .25D0,  .25D0, -.25D0, -.25D0, .25D0, -.25D0,
     +          -.25D0, -.25D0,  .25D0,  .25D0,  -.25D0, .25D0,
     +           .25D0,  .25D0, .25D0, -.25D0, .25D0, .25D0/
      DATA IEEE/1,2,3,5,6,4,7,8,9/
      SAVE EXNOT
C
C---MATRICE NON SYMETRIQUE
      NSTOC   = -1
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
         NINDI   = 1
         EXNOT   = NOTELF(1) 
         NMMAST  = 14 + (NCONTS * 4 * NOEUDS )*(INT(EXNOT/100)+1)*NBREMO
         LVOLM  = 45*NBREMO*(INT(EXNOT/100)+1)
         RETURN
      END IF

      NXIM   = INT ( EXNOT /100 ) + 1
      NMMAST = 14 + NBREMO * (  NCONTS * 4 * NOEUDS ) * NXIM
      NNN    = 4 * NCONTS * NOEUDS * NXIM 
      NNN2   = NNN / 2
C
C    CALCUL DU DETERMINANT ET DE DFINV
C    ---------------------------------
      DF(1,1) = .25D0* ( X(2)-X(1) + X(3)-X(4) + X(6)-X(5) + X(7)-X(8))
      DF(2,1) = .25D0* ( X(4)-X(1) + X(3)-X(2) + X(8)-X(5) + X(7)-X(6))
      DF(3,1) = .25D0* ( X(5)-X(1) + X(6)-X(2) + X(7)-X(3) + X(8)-X(4))
      DF(1,2) = .25D0* ( Y(2)-Y(1) + Y(3)-Y(4) + Y(6)-Y(5) + Y(7)-Y(8))
      DF(2,2) = .25D0* ( Y(4)-Y(1) + Y(3)-Y(2) + Y(8)-Y(5) + Y(7)-Y(6))
      DF(3,2) = .25D0* ( Y(5)-Y(1) + Y(6)-Y(2) + Y(7)-Y(3) + Y(8)-Y(4))
      DF(1,3) = .25D0* ( Z(2)-Z(1) + Z(3)-Z(4) + Z(6)-Z(5) + Z(7)-Z(8))
      DF(2,3) = .25D0* ( Z(4)-Z(1) + Z(3)-Z(2) + Z(8)-Z(5) + Z(7)-Z(6))
      DF(3,3) = .25D0* ( Z(5)-Z(1) + Z(6)-Z(2) + Z(7)-Z(3) + Z(8)-Z(4))
C
      CALL AINV3D(DF,DFINV,DELTA)
C
C    CALCUL DE DFINV * DP
C    --------------------
      CALL AB0D(3,3,8,DFINV,DP,DFIDP)

C  INITIALISATION A ZERO DE CNTR3
      CALL AZEROD(1,1,NNN,CNTR3)
C
C    DEFINITION DES TABLEAUX 2 ET 3
C    ------------------------------
      ICNTR1( 1) = 1
      ICNTR1( 2) = 10
      ICNTR1( 3) = 14
      ICNTR1( 4) = 2
      ICNTR1( 5) = 3
      ICNTR1( 6) = 1
      ICNTR1( 7) = NTYTA
      ICNTR1( 8) = NCONTS 
      ICNTR1( 9) = 4 * NOEUDS
      ICNTR1(10) = NOPTIO
C
      IF ( INDICV .EQ. 0 ) THEN
         F1(9) = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8))/8.
         F2(9) = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8))/8.
         F3(9) = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8))/8.
      END IF
      CNTR2(1) = F1(9)
      CNTR2(2) = F2(9)
      CNTR2(3) = F3(9)
C
C  MATRICE DES GRADIENTS DES FONCTIONS DE FORME
C  DANS LA BASE (U1,..,U8,V1,..,V8,W1,..,W8,PHIi i=1,8)
C
      CALL AZEROD(9,32,1,D)
      DO 5 J=1,8
          D(1,J)    = DFIDP(1,J)
          D(2,J+8)  = DFIDP(2,J)
          D(3,J+16) = DFIDP(3,J)
          D(4,J+8)  = DFIDP(3,J)
          D(4,J+16) = DFIDP(2,J)
          D(5,J)    = DFIDP(3,J)
          D(5,J+16) = DFIDP(1,J)
          D(6,J)    = DFIDP(2,J)
          D(6,J+8)  = DFIDP(1,J)
          D(7,J+24) = DFIDP(1,J)
          D(8,J+24) = DFIDP(2,J)
          D(9,J+24) = DFIDP(3,J)
 5    CONTINUE 
C
C  AFFECTATION DES COEFFICIENTS D'ELASTICITE ET DE PIEZO
      CALL PDONVO(VOLM,C(1,1,1),NOTELF(1))
      NIN3 = 1
      IF (NOTELF(1).EQ.101) THEN
         CALL PDONVO(VOLM(12),C(1,1,2),NOTELF(1))
         NIN3 = 2
      ELSE IF (NOTELF(1).EQ.102) THEN
         CALL PDONVO(VOLM(46),C(1,1,2),NOTELF(1))
         NIN3 = 2
      END IF
C
C-- CALCUL DE CD
       DO 20 IND3 = 1,NIN3
          CALL AB0D(9,9,32,C(1,1,IND3),D,CD(1,1,IND3))
 20    CONTINUE
C
C  STOCKAGE DE LA MATRICE NON SYMETRIQUE DANS CNTR3
C  ET REORGANISATION DANS LA BASE (Ui,Vi,Wi,PHIi) i=1,4
C
      KK = 0
      DO 8 J=1,NOEUDS
         DO 7 JDL=1,4
            J0 = (JDL-1)*NOEUDS + J
            DO 6 ICNT=1,NCONTS
               KK = KK + 1
               DO 21 IND3 = 1,NIN3
                  KK1 = KK + NNN2*(IND3-1) 
                  CNTR3(KK1) =CD(IEEE(ICNT),J0,IND3)/DELTA
 21            CONTINUE
 6          CONTINUE
 7       CONTINUE
 8    CONTINUE
      RETURN
      END
