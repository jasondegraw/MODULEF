      SUBROUTINE ER3R2D(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,LTRAV,TRAV,NFPOBA,AE,
     +                  LVECT,INDICE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT PENT3R2D ELASTIQUE
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU
C NOCAL  : 1 POUR LE PREMIER APPEL, 2 ENSUITE
C NOTEL  : OPTION DE TRAITEMENT DE L ELEMENT >0 ISOTROPE , <0 ANISOTROPE
C NMMAST : NOMBRE DE MOTS DE LA MATRICE
C NTYTA  : TYPE DE LA MATRICE (5:REELLE DOUBLE PRECISION)
C NINDI  : NOMBRE D INDICES (1)
C NSTOC  : CODE DE STOCKAGE
C X,Y,Z  : COORDONNEES DES POINTS DE L ELEMENT
C VOL    : MATRICE DE L ELASTICITE SI NOTEL<0
C          VOL(1)=MODULE YOUNG VOL(2)=COEFFICIENT DE POISSON SI NOTEL>0
C LVOL   : NOMBRE DE MOTS DU TABLEAU VOL
C
C PARAMETRES RESULTATS :
C --------------------
C AE     : MATRICE DE RIGIDITE DE L ELEMENT
C          SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS ET DE LA GAUCHE
C          VERS LA DROITE EST STOCKEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :J.N.RICHET    LAN189   1979   PL.GEORGE  D STEER
C ......................................................................
      DOUBLE PRECISION AE(LVECT,*),VOL(*)
      DIMENSION M(*),X(LVECT,*),Y(LVECT,*),Z(LVECT,*),NOTEL(LVECT,*),
     +   TRAV(LTRAV)
      INTEGER IJT(15,3),INDICE(4,4)
      COMMON/PAQUET/IPAQUE
      DATA IA3R25,IA3R23/0,0/
      DATA IJT/1,4,7,10,13,16,19,22,25,28,31,34,37,40,43,
     +         2,5,8,11,14,17,20,23,26,29,32,35,38,41,44,
     +         3,6,9,12,15,18,21,24,27,30,33,36,39,42,45/
C
      IPAQUE = 1
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      N3R25  = ICHAR4('3R25')
      N3R23  = ICHAR4('3R23')
      NSTOC  = 1
      NMMAST = 1035*NBREMO*LVECT
      IF (NOCAL.EQ.1) THEN
         IF (NOTEL(1,1).GT.0) THEN
            LTRAV = 993*LVECT*NBREMO + 64*LVECT
            LVOL = 2*NBREMO
         ELSE IF (NOTEL(1,1).EQ.-1.OR.NOTEL(1,1).EQ.-21) THEN
            LTRAV = 977*LVECT*NBREMO + 64*LVECT
            LVOL = 9*NBREMO
         ELSE
            LTRAV = 1608*LVECT*NBREMO + 64*LVECT
            LVOL = 21*NBREMO
         END IF
         NINDI  = 2
C
C        CALCUL DE LA RIGIDITE ELEMENTAIRE
C
            CALL FINDEL(M,NTYTA,N3R25,IA3R25,NFPOBA)
            CALL FINDEL(M,NTYTA,N3R23,IA3R23,NFPOBA)
         RETURN
         ELSE
            CALL FINDIA(N3R25,IA3R25)
            IF (IA3R25.LE.0) CALL FINDEL(M,NTYTA,N3R25,IA3R25,NFPOBA)
            CALL FINDIA(N3R23,IA3R23)
            IF (IA3R23.LE.0) CALL FINDEL(M,NTYTA,N3R23,IA3R23,NFPOBA)
C
         NNO    = M(IA3R25+1)
         NPI    = M(IA3R25+2)
         NPO    = 6
         NBAR   =14
C
         IAPOIR = IA3R25 + 6
         IAPR   = IAPOIR + NBREMO*NPI
         IADPR  = IAPR + NBREMO*NNO*NPI
         IAPR1  = IA3R23 + 6 + NBREMO*NPI
         IADPR1 = IAPR1 + NPO*NBREMO*NPI
         IADF   = 1 + NPI*LVECT*NBREMO
         IADFIN = IADF + 9*LVECT*NBREMO
         IAA2   = IADFIN + 9*LVECT*NBREMO
         IAXINT = IAA2 + LVECT*3*NNO*NPI*NBREMO
         IAYINT = IAXINT + NPI*LVECT
         IAZINT = IAYINT + NPI*LVECT
C DECALAGE POUR AVOIR ADRESSE PAIRE
         IAVOL1 = IAZINT + (NPI+1)*LVECT
C
         IF (NOTEL(1,1).GE.0) THEN
C           CAS ISOTROPE
C           -------------------------------------------
            CALL ER3C2Y (NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOIR),M(IAPR1),NBAR,
     +                   M(IADPR),M(IADPR1),NOTEL,NDSDE,LVOL/NBREMO,
     +                   VOL,TRAV(IAVOL1),AE,LVECT,TRAV(1),TRAV(IADF),
     +                   TRAV(IADFIN),TRAV(IAXINT),TRAV(IAYINT),
     +                   TRAV(IAZINT),TRAV(IAA2))
         ELSE IF (NOTEL(1,1).EQ.-1.OR.NOTEL(1,1).EQ.-21) THEN
C           CAS ORTHOTROPE
C           -------------------------------------------
            CALL ER3C2Y (NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOIR),M(IAPR),NBAR,
     +                   M(IADPR),M(IADPR1),NOTEL,NDSDE,LVOL/NBREMO,
     +                   VOL,VOL,AE,LVECT,TRAV(1),TRAV(IADF),
     +                   TRAV(IADFIN),TRAV(IAXINT),TRAV(IAYINT),
     +                   TRAV(IAZINT),TRAV(IAA2))
         ELSE
C           CAS ANISOTROPE
C           -------------------------------------------
            IAELAS = IAZINT + (NPI + 1)*LVECT
            IAG    = IAELAS + 36*LVECT*NBREMO
            IAG11  = IAG    + 81*LVECT*NBREMO
            IAG12  = IAG11  + 9*LVECT*NBREMO
            IAG13  = IAG12  + 9*LVECT*NBREMO
            IAG23  = IAG13  + 9*LVECT*NBREMO
            IAG22  = IAG23  + 9*LVECT*NBREMO
            IAG33  = IAG22  + 9*LVECT*NBREMO
            IAA1   = IAG33  + 9*LVECT*NBREMO
            IAAUX  = IAA1   + 400*LVECT*NBREMO
            CALL ER3C2X(NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOIR), M(IAPR),NBAR,
     +                  M(IADPR),M(IADPR1),NOTEL,NDSDE,VOL,AE,LVECT,
     +                  TRAV(1),TRAV(IADF),TRAV(IADFIN),TRAV(IAXINT),
     +                  TRAV(IAYINT),TRAV(IAZINT),TRAV(IAA2),
     +                  TRAV(IAELAS),TRAV(IAG),TRAV(IAG11),TRAV(IAG12),
     +                  TRAV(IAG13),TRAV(IAG23),TRAV(IAG22),TRAV(IAG33),
     +                  TRAV(IAA1),TRAV(IAAUX))
         END IF
         INDICE(2,1) = LVECT
         INDICE(2,2) = 1035
         INDICE(2,4) = 2
      END IF
      END
