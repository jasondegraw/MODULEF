      SUBROUTINE AXNOD1(NEL,I,NECN,PIZ,BETA,AXNOD)
C ********************************************************* C
C                                                           C
C                   S.P.AXNOD1                              C
C                   ----------                              C
C ********************************************************* C
C                                                           C
C BUT  : CALCUL DES AXES NODAUX AU NOEUD I.                 C
C ---                                                       C
C                                                           C
C PARAMETRES D'ENTREE:                                      C
C -------------------                                       C
C      I: NUMERO DU NOEUD                                   C
C    NEL: NEL(1)=0; NEL(I+1)-NEL(I)=NOMBRE D ELEMENTS       C
C         QUI CONTIENNENT LE NOEUD I                        C
C   NECN: SI K=NEL(I) -> NECN(K+L)=NUMERO DU L-IEME         C
C         ELEMENT CONTENANT LE NOEUD I                      C
C    PIZ: TABLEAU DES PLANS DES ELEMENTS (CFR. S.P. PLANEL) C
C   BETA: PARAMETRE DE TOLERANCE REEL SIMPLE PRECISION      C
C         DEUX DROITES SONT CONSIDEREES COINCIDANTES QUAND  C
C         L ANGLE ENTRE ELLES EST PLUS PETIT OU EGAL A BETA C
C         BETA=1.E-6 (OU 1.E-7) EST CONSEILLE               C
C                                                           C
C PARAMETRES RESULTATS:                                     C
C --------------------                                      C
C  AXNOD: TABLEAU DES AXES NODAUX (ASSOCIE A LA S.D. COOR)  C
C         SOIENT: X1,X2,X3 LES AXES NODAUX,                 C
C                 X ,Y ,Z  LES AXES GLOBAUX,                C
C                 XY=COSINUS(XY)                            C
C         AXNOD(1,1)=X1X AXNOD(1,2)=X1Y AXNOD(1,3)=X1Z      C
C         AXNOD(2,1)=X2X AXNOD(2,2)=X2Y AXNOD(2,3)=X2Z      C
C         AXNOD(3,1)=X3X AXNOD(3,2)=X3Y AXNOD(3,3)=X3Z      C
C                                                           C
C ********************************************************* C
C                                                           C
C  PROGRAMMEUR: DONATELLA MARINI                            C
C               IAN-CNR  PAVIA  MAI 1981                C
C ********************************************************* C
      DOUBLE PRECISION PIZ,P1,P2, PP1,PP2,
     +                  PP3,ALFA,AXNOD,AUS,AQ,
     +                  A,B,C,A1,B1,C1,A2,B2,C2
      DIMENSION AXNOD(*),PIZ(*),NECN(*),NEL(*),P1(3),P2(3)
      ALFA=DBLE(BETA)
      ALFA=1.D0-0.5D0*ALFA*ALFA
      IPUNT=NEL(I)
      NUMEL=NEL(I+1)-IPUNT
      IE=NECN(IPUNT+1)
C
C  P1=COEFFICIENTS DU PREMIER PLAN CONTENANT LE NOEUD I
C
      K0=(IE-1)*3
      P1(1)=PIZ(K0+1)
      P1(2)=PIZ(K0+2)
      P1(3)=PIZ(K0+3)
C
C  SI UN SEUL ELEMENT CONTIENT LE NOEUD => AXES NODAUX=AXES LOCAUX
C  SINON: BOUCLE SUR LES ELEMENTS
C
      IF(NUMEL-1) 19,19,11
   11 CONTINUE
C  BOUCLE SUR LES ELEMENTS
      DO 14 L=2,NUMEL
C  CALCUL DU L-IEME PLAN
      IE=NECN(IPUNT+L)
      K0=(IE-1)*3
      P2(1)=PIZ(K0+1)
      P2(2)=PIZ(K0+2)
      P2(3)=PIZ(K0+3)
C  COMPARAISON AVEC LE PLAN P1
      AQ=P1(1)*P2(1)+P1(2)*P2(2)+P1(3)*P2(3)
      AUS=DABS(AQ)
      IF(AUS.LT.ALFA) GO TO 2
   14 CONTINUE
C  LES ELEMENTS CONTENANTS LE NOEUD SONT CO-PLANAIRES
C
      GO TO 19
    2 CONTINUE
C  LE PLAN DU L-IEME ELEMENT EST DIFFERANT DE P1
C  SI C'EST LE DERNIER ELEMENT => AXES NODAUX A CHOISIR
C  SINON BOUCLE SUR LES ELEMENTS
C
      IF(L-NUMEL)13,21,21
   13 LP=L+1
C  BOUCLE SUR LES ELEMENTS
      DO 15 LL=LP,NUMEL
C  CALCUL DU L-IEME PLAN
      IE=NECN(IPUNT+LL)
      K0=(IE-1)*3
      PP1=PIZ(K0+1)
      PP2=PIZ(K0+2)
      PP3=PIZ(K0+3)
C  COMPARAISON AVEC P1
      AQ=P1(1)*PP1+P1(2)*PP2+P1(3)*PP3
      AUS=DABS(AQ)
      IF(AUS.GE.ALFA) GO TO 15
C  LE PLAN PL NE COINCIDE AVEC P1
C  COMPARAISON AVEC P2
C
      AQ=P2(1)*PP1+P2(2)*PP2+P2(3)*PP3
      AUS=DABS(AQ)
      IF(AUS.LT.ALFA) GO TO 20
   15 CONTINUE
   21 CONTINUE
C
C
C  LES ELEMENTS QUI CONTIENNENT LE NOEUD SE DISPOSENT
C  EN DEUX GROUPS DE PLANS
C  AXES NODAUX CHOISIS DE LA FACON SUIVANTE:
C     X1: DROITE INTERSECTION DES DEUX PLANS
C     X3: MOYENNE DES NORMALES AUX DEUX PLANS
C     X2: PRODUIT VECTORIEL X3,X1
C
C  A,B,C: DIRECTION X3
      A=P1(1)+P2(1)
      B=P1(2)+P2(2)
      C=P1(3)+P2(3)
C
C    NORMALISATION
C
      AUS=DSQRT(A*A+B*B+C*C)
      A=A/AUS
      B=B/AUS
      C=C/AUS
C
C  INTERSECTION DES DEUX PLANS
C  =>A2,B2,C2: DIRECTION X1
C
      A2=B*P2(3)-P2(2)*C
      B2=-A*P2(3)+P2(1)*C
      C2=A*P2(2)-P2(1)*B
C  NORMALISATION
C
      AUS=DSQRT(A2*A2+B2*B2+C2*C2)
      A2=A2/AUS
      B2=B2/AUS
      C2=C2/AUS
C
C   PRODUIT VECTORIEL X3,X1
C  => A1,B1,C1: DIRECTION X2
C
      A1=B*C2-B2*C
      B1=-A*C2+A2*C
      C1=A*B2-A2*B
      GO TO 42
   19 CONTINUE
C
C  LES ELEMENTS CONTENANTS LE NOEUD SONT CO-PLANAIRES
C  => AXES NODAUX = AXES LOCAUX
C  (X1,X2 DANS LE PLAN, X3 NORMAL AU PLAN)
C
C  A,B,C : DIRECTION X3
      A=P1(1)
      B=P1(2)
      C=P1(3)
      AQ=A*A
      IF(AQ.GE.0.5D0) GO TO 41
   40 CONTINUE
C  LA NORMALE AU PLAN N'EST PAS L'AXE X
C  CALCUL DU PLAN DES POINTS (0,0,0),(A,B,C),(1,0,0)
C  => A1,B1,C1: DIRECTION X2
C
      A1=0.D0
      B1= C
      C1=-B
C   NORMALISATION
      AUS=DSQRT(1.D0-AQ)
      B1=B1/AUS
      C1=C1/AUS
C
C  INTERSECTION DES DEUX PLANS
C  => A2,B2,C2: DIRECTION X1
      A2=AUS
      B2= A*C1
      C2=-A*B1
      GO TO 42
   41 CONTINUE
C
C  LA NORMALE AU PLAN N'EST PAS L'AXE Y
C  CALCUL DU PLAN DES POINTS (0,0,0),(A,B,C),(0,1,0)
C  => A1,B1,C1: DIRECTION X2
C
      A1=-C
      B1=0.D0
      C1=A
C  NORMALISATION
      AUS=DSQRT(AQ+C*C)
      A1=A1/AUS
      C1=C1/AUS
C
C  INTERSECTION DES DEUX PLANS
C  => A2,B2,C2: DIRECTION X1
C
      A2=-B*C1
      B2=AUS
      C2= A1*B
      GO TO 42
   20 CONTINUE
C
C  AXES NODAUX = AXES GLOBAUX
C
      A=0.D0
      B=0.D0
      C=1.D0
      A1=0.D0
      B1=1.D0
      C1=0.D0
      A2=1.D0
      B2=0.D0
      C2=0.D0
   42 CONTINUE
      AXNOD(1)=A2
      AXNOD(4)=B2
      AXNOD(7)=C2
      AXNOD(2)=A1
      AXNOD(5)=B1
      AXNOD(8)=C1
      AXNOD(3)=A
      AXNOD(6)=B
      AXNOD(9)=C
      END
