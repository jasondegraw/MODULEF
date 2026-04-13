      SUBROUTINE EC3POR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     + Z,VOL,LVOL,NSIGMA,XSIGMA,DSIGMA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DES COEFFICIENTS PERMETTANT DE CALCULER PAR
C  REMONTER :   - L EFFORT NORMAL
C               - LE MOMENT DE TORSION
C               - LE MOMENT DE FLEXION SUR L AXE NATUREL Y
C               - LE MOMENT DE FLEXION SUR L AXE NATUREL Z
C ( LES MOMENTS DE FLEXION DONT CALCULES AU POINT MILIEU )
C  LES VALEURS SONT ALGEBRIQUES.
C  ---    SEGM 3BAR
C  PARAMETRES : VOIR BROCHURE 95
C   -----------------------------------------------------------------
C  VOL(1,2,3,4,5,6,7,8)  :  - VOL(1,2,3) PERMET DE DEFINIR LA
C  DIRECTION 'Y' LIEE AU REPERE NATUREL : LES 2 EXTREMITES
C  DE LA POUTRE ET  VOL(1,2,3) DEFINISSENT UN PLAN CONTENANT
C  CETTE DIRECTION . LA DIRECTION 'X' EST PORTEE PAR L AXE .
C  'Z' EST PERPENDICULAIRES AUX DIRECTIONS PRECEDENTES.
C                           - VOL(4) : INERTIE PRINCIPALE SUR 'Y'
C                           - VOL(5) : INERTIE PRINCIPALE SUR 'Z'
C                           - VOL(6) : SECTION
C                           - VOL(7) : 'G' RIGIDITE A LA TORSION
C                           - VOL(8) : 'E' MODULE DE YOUNG
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : C.COMPE INRIA AOUT 1986
C  ...................................................................
      REAL X(2),Y(2),Z(2)
      DOUBLE PRECISION VOL(*),DSIGMA(4,12),C2(6),S2(6),H2(6),HS(3,3),
     +VAR,LAMBDA(3,3),IY,IZ,E,G,S,AL,AL2,MC(3,3)
      DIMENSION NSIGMA(10),XSIGMA(12)
      COMMON/THELA0/I,INDICS,K,L,C2,S2,H2,HS,AL,AL2,LAMBDA,MC,NWW(926)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 22 + 48*NBREMO
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LVOL  = 8*NBREMO
      RETURN
C
    2 IF(INDICS-1) 3,4,4
    3 CALL TH3POR(X,Y,Z,VOL(1),VOL(2),VOL(3))
      INDICS = 1
C
C   CALCUL DES CONTRAINTES ELEMENTAIRES
C --- PREMIERE PARTIE DU TABLEAU
    4  NSIGMA(1)= 1
       NSIGMA(2)= 10
       NSIGMA(3)= 22
       NSIGMA(4)= 2
       NSIGMA(5)= 3
       NSIGMA(6)= 4
       NSIGMA(7)= NTYTA
       NSIGMA(8)= 4
       NSIGMA(9)= 12
       NSIGMA(10)= 0
C --- DEUXIEME PARTIE DU TABLEAU
       XSIGMA(1)= (X(1)+X(2))/2.
       XSIGMA(2)= (Y(1)+Y(2))/2.
       XSIGMA(3)= (Z(1)+Z(2))/2.
C --------XSIGMA CONTIENT EGALEMENT LES DIRECTIONS DES AXES NATURELS:
       DO 11 JJ=1,3
         XSIGMA(3+JJ) = SNGL(LAMBDA(1,JJ))
         XSIGMA(6+JJ) = SNGL(LAMBDA(2,JJ))
         XSIGMA(9+JJ) = SNGL(LAMBDA(3,JJ))
   11 CONTINUE
C --- TROISIEME PARTIE DU TABLEAU
       IY = VOL(4)
       IZ = VOL(5)
       S =  VOL(6)
       G  = VOL(7)
       E  = VOL(8)
C ----------- POUR LE CALCUL DE L EFFORT NORMAL :
       VAR = (S*E)/AL
       DO 5 JJ=1,3
       DSIGMA(1,JJ+6)= LAMBDA(1,JJ)*VAR
       DSIGMA(1,JJ)  = -DSIGMA(1,JJ+6)
       DSIGMA(1,JJ+3)= 0.D00
       DSIGMA(1,JJ+9)= 0.D00
    5  CONTINUE
C ---------- POUR LE CALCUL DU MOMENT DE TORSION :
       VAR = G/AL
       DO 6 JJ=1,3
       DSIGMA(2,JJ+9) = LAMBDA(1,JJ)*VAR
       DSIGMA(2,JJ+3) = -DSIGMA(2,JJ+9)
       DSIGMA(2,JJ)   = 0.D00
       DSIGMA(2,JJ+6) = 0.D00
    6  CONTINUE
C ------------- POUR LE CALCUL DU MOMENT DE FLEXION 'XY' :
       VAR =(E*IZ)/AL
       DO 7 JJ =1,3
       DSIGMA(3,JJ+9) = VAR*LAMBDA(3,JJ)
       DSIGMA(3,JJ+3) = - DSIGMA(3,JJ+9)
       DSIGMA(3,JJ)   = 0.D00
       DSIGMA(3,JJ+6) = 0.D00
    7  CONTINUE
C ---------- POUR LE CALCUL DU MOMENT DE FLEXION SUR 'XZ' :
       VAR = (E*IY)/AL
       DO 8 JJ = 1,3
       DSIGMA(4,JJ+9) = VAR*LAMBDA(2,JJ)
       DSIGMA(4,JJ+3) = - DSIGMA(4,JJ+9)
       DSIGMA(4,JJ)   = 0.D00
       DSIGMA(4,JJ+6) = 0.D00
    8  CONTINUE
C
C
      END
