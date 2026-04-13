      SUBROUTINE AXNOD2(NEL,I,NECN,PIZ,BETA,AXNOD,VAX,NF)
C ********************************************************* C
C                                                           C
C                   S.P.AXNOD2                              C
C                   ----------                              C
C ********************************************************* C
C                                                           C
C BUT  : CALCUL DES AXES NODAUX AU NOEUD I.                 C
C ---    2 CAS: LES DEUX DIRECTIONS X1,X2 SONT DONNEES  C
C               OU LA SEULE DIRECTION X1 EST DONNEE         C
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
C    VAX: TABLEAU DES AXES NODAUX FOURNIS PAR               C
C         L UTILISATEUR                                     C
C     NF: ADRESSE DANS VAX
C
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
C   PROGRAMMEURS: LUCIA DELLA CROCE - DONATELLA MARINI      C
C               IAN-CNR  PAVIA  MAI 1981                C
C ********************************************************* C
      DOUBLE PRECISION PIZ,P1,P2, PP1,PP2,VAX,
     +                  PP3,ALFA,AXNOD,AUS,AQ,
     +                  A,B,C,A1,B1,C1,A2,B2,C2
      DIMENSION AXNOD(*),PIZ(*),NECN(*),NEL(*),P1(3),P2(3),VAX(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  101 FORMAT(//,1X,'ERREUR SP AXNOD2: LES AXES FOURNIS AU NOEUD',I10,/1X
     +,16('-'),2X,'NE SONT PAS ORTHOGONAUX')
  102 FORMAT(//,1X,'ERREUR SP AXNOD2: L AXE X1 FOURNI AU NOEUD',I10,/1X,
     +16('-'),2X,'COINCIDE AVEC L AXE X3 CALCULE')
  103 FORMAT(//,1X,'ERREUR SP AXNOD2: LA DIRECTION X1 DONNEE AU NOEUD',I
     +10,/1X,16('-'),2X,'NE SUFFIT PAS A LA DETERMINATION DES AXES NODAU
     +X')
  104 FORMAT(//,1X,'ERREUR SP AXNOD2: L AXE X1 DONNE AU NOEUD',I10/1X,16
     +('-'),2X,'N EST PAS LA DROITE INTERSECTION DES DEUX PLANS')
C
      IF(NF.LT.0) GO TO 32
C  LES DEUX AXES X1,X2, SONT FOURNIS
C  X1,X2 SONT-ILS ORTHOGONAUX ?
C
      A2=VAX(1)
      B2=VAX(2)
      C2=VAX(3)
      A1=VAX(4)
      B1=VAX(5)
      C1=VAX(6)
      AUS=A2*A1+B2*B1+C2*C1
      AUS=DABS(AUS)
      IF(AUS.LE.1.D-12) GO TO 1
      WRITE (IMPRIM,101) I
      STOP
    1 CONTINUE
C
C  CONTROL DE NORMALISATION
C
      AUS=DSQRT(A2*A2+B2*B2+C2*C2)
      A2=A2/AUS
      B2=B2/AUS
      C2=C2/AUS
      AUS=DSQRT(A1*A1+B1*B1+C1*C1)
      A1=A1/AUS
      B1=B1/AUS
      C1=C1/AUS
C
C  CALCUL DE X3 = PRODUIT VECTORIEL X1,X2
C
      A=B2*C1-B1*C2
      B=-A2*C1+A1*C2
      C=A2*B1-A1*B2
      GO TO 42
C  LA SEULE DIRECTION X1 EST DONNEE
C  CALCUL DE X2,X3
   32 CONTINUE
      A2=VAX(1)
      B2=VAX(2)
      C2=VAX(3)
C
C  NORMALISATION
C
      AUS=DSQRT(A2*A2+B2*B2+C2*C2)
      A2=A2/AUS
      B2=B2/AUS
      C2=C2/AUS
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
C   X1: DONNE PAR L UTILISATEUR
C   X3: MOYENNE DES NORMALES AUX DEUX PLANS
C   X2: PRODUIT VECTORIEL X3,X1
C
C  A,B,C: INTERSECTION DE P1,P2
      A=P1(2)*P2(3)-P2(2)*P1(3)
      B=-P1(1)*P2(3)+P1(3)*P2(1)
      C=P1(1)*P2(2)-P2(1)*P1(2)
C
C  CONFRONT AVEC X1
C
      AQ=A*A2+B*B2+C*C2
      AUS=DABS(AQ)
      IF(AUS.GE.ALFA) GO TO 35
      WRITE (IMPRIM,104) I
      STOP
   35 CONTINUE
C
C  A,B,C: DIRECTION X3
C
      A=P1(1)+P2(1)
      B=P1(2)+P2(2)
      C=P1(3)+P2(3)
C
C  NORMALISATION
C
      AUS=DSQRT(A*A+B*B+C*C)
      A=A/AUS
      B=B/AUS
      C=C/AUS
C
C   CALCUL DE A1,B1,C1 => DIRECTION X2 = PRODUIT VECTORIEL X3,X1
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
C   X1 ET X3 SONT-ILS ORTHOGONAUX ?
C
      AUS=A*A2+B*B2+C*C2
      AUS=DABS(AUS)
      IF(AUS.LE.1.D-12) GO TO 33
      WRITE (IMPRIM,102) I
      STOP
   33 CONTINUE
C
C   A1,B1,C1: DIRECTION X2
C
      A1=B*C2-B2*C
      B1=-A*C2+A2*C
      C1=A*B2-A2*B
      GO TO 42
   20 CONTINUE
      WRITE (IMPRIM,103) I
      STOP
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
