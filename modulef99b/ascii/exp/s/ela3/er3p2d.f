      SUBROUTINE ER3P2D(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,LTRAV,TRAV,NFPOBA,AE,
     +                  LVECT,INDICE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT TETRA3P2C 
C ---   ELASTIQUE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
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
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :  D STEER    INRIA 1990
C .....................................................................
      DOUBLE PRECISION AE(LVECT,*),VOL(*)
      DIMENSION M(*),X(LVECT,*),Y(LVECT,*),Z(LVECT,*),NOTEL(LVECT,*),
     &TRAV(LTRAV)
      INTEGER IJT(10,3),INDICE(4,4)
      COMMON/PAQUET/IPAQUE
      DATA IA3P25,IA3P23/0,0/
      DATA IJT/ 1,4,7,10,13,16,19,22,25,28,
     &          2,5,8,11,14,17,20,23,26,29,
     &          3,6,9,12,15,18,21,24,27,30/
C
      IPAQUE = 1
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      N3P25  = ICHAR4('3P25')
      N3P23  = ICHAR4('3P23')
      NSTOC  = 1
      NMMAST = 465*NBREMO*LVECT
      IF (NOCAL.EQ.1) THEN
         IF (NOTEL(1,1).GT.0) THEN
            LTRAV = 492*LVECT*NBREMO + 46*LVECT
            LVOL = 2*NBREMO
         ELSE IF (NOTEL(1,1).EQ.-1.OR.NOTEL(1,1).EQ.-21) THEN
            LTRAV = 483*LVECT*NBREMO + 46*LVECT
            LVOL = 9*NBREMO
         ELSE
            LTRAV = 1114*LVECT*NBREMO + 46*LVECT
            LVOL = 21*NBREMO
         END IF
         NINDI  = 2
C
C        CALCUL DE LA RIGIDITE ELEMENTAIRE
C
            CALL FINDEL(M,NTYTA,N3P25, IA3P25, NFPOBA)
            CALL FINDEL(M,NTYTA,N3P23, IA3P23, NFPOBA)
          RETURN
        ELSE
            CALL FINDIA(N3P25, IA3P25)
            IF (IA3P25.LE.0) CALL FINDEL(M,NTYTA,N3P25, IA3P25, NFPOBA)
            CALL FINDIA(N3P23, IA3P23)
            IF (IA3P23.LE.0) CALL FINDEL(M,NTYTA,N3P23, IA3P23, NFPOBA)
C
         NNO    = M(IA3P25+1)
         NPI    = M(IA3P25+2)
         NPO    = 4
         IAPOI  = IA3P25 + 6
         IAPOL  = IAPOI + NBREMO*NPI
         IAVDP  = IAPOL + NBREMO*NNO*NPI
         IAVP1  = IA3P23 + 6 +NBREMO*NPI
         IAVDP1 = IAVP1 + NPO*NBREMO*NPI
         NBAR   = 1
         IADF   = 1 + NPI*LVECT*NBREMO
         IADFIN = IADF + 9*LVECT*NBREMO
         IAA2   = IADFIN + 9*LVECT*NBREMO
         IAXINT = IAA2 + LVECT*3*NNO*NPI*NBREMO
         IAYINT = IAXINT +NPI*LVECT
         IAZINT = IAYINT +NPI*LVECT
C DECALAGE POUR AVOIR ADRESSE PAIRE
         IAVOL1 = IAZINT + (NPI+1)*LVECT
C
         IF (NOTEL(1,1).GE.0) THEN
C           CAS ISOTROPE
C           -------------------------------------------
            CALL ER3C2Y (NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOI),M(IAVP1),NBAR,
     +                   M(IAVDP),M(IAVDP1),NOTEL,NDSDE,LVOL/NBREMO,
     +                   VOL,TRAV(IAVOL1),AE,LVECT,TRAV(1),
     +                   TRAV(IADF),TRAV(IADFIN),TRAV(IAXINT),
     +                   TRAV(IAYINT),TRAV(IAZINT),TRAV(IAA2))
         ELSE IF (NOTEL(1,1).EQ.-1.OR.NOTEL(1,1).EQ.-21) THEN
C           CAS ORTHOTROPE
C           -------------------------------------------
            CALL ER3C2Y (NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOI),M(IAPOL),NBAR,
     +                   M(IAVDP),M(IAVDP1),NOTEL,NDSDE,LVOL/NBREMO,
     +                   VOL,VOL,AE,LVECT,TRAV(1),
     +                   TRAV(IADF),TRAV(IADFIN),TRAV(IAXINT),
     +                   TRAV(IAYINT),TRAV(IAZINT),TRAV(IAA2))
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
            CALL ER3C2X(NNO,NPO,X,Y,Z,NPI,IJT,M(IAPOI), M(IAPOL),NBAR,
     +                  M(IAVDP),M(IAVDP1),NOTEL,NDSDE,VOL,AE,LVECT,
     +                  TRAV(1),TRAV(IADF),TRAV(IADFIN),TRAV(IAXINT),
     +                  TRAV(IAYINT),TRAV(IAZINT),TRAV(IAA2),
     +                  TRAV(IAELAS),TRAV(IAG),TRAV(IAG11),TRAV(IAG12),
     +                  TRAV(IAG13),TRAV(IAG23),TRAV(IAG22),TRAV(IAG33),
     +                  TRAV(IAA1),TRAV(IAAUX))
         END IF
         INDICE(2,1) = LVECT
         INDICE(2,2) = 465
         INDICE(2,4) = 2
      END IF
      END
