      SUBROUTINE ESARGA(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE DE L ELEMENT DE COQUE TRIA-ARGA
C  ---     (GANEV-ARGYRIS).
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE INITIALISATIONS A FAIRE. 2 SINON
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI)
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE)
C   X , Y   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   SUR     : TABLEAU DONNEES PHYSIQUES SURFACIQUES ( VALEURS
C             DES CHARGES AUX 12 POINTS D INTEGRATION NUMERIQUE )
C   LSUR    : NOMBRE DE MOTS DU TABLEAU SUR
C   NDSM    : NOMBRE DE CAS DE CHARGE
C  PARAMETRE DE SORTIE  :
C  --------------------
C   BE      : TABLEAU DES SECONDS MEMBRES ( BE(NDSM,63) )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : A. HASSIM INRIA JANVIER 1984
C ...................................................................
      DOUBLE PRECISION BE(NDSM,51),SUR(NDSM,120),X21,X31,Y21,Y31,XI,
     +         YI,DELTA,TDA,BG,TDG,CB,POIDS,DLA,DLG,PHI,RA,ACON,BMIX,
     +         PVEC,GLAM,GM,ACOV(3),BCOV(3),SOMME,DIFFE,F(12),COE,
     +         BNOY(51),BLOC1(15),BLOC2(15),BLOC3(21)
      DIMENSION X(3),Y(3),NPERMU(51)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     +              BG(2,3),TDA(21,21),NWW(116)
      COMMON/GEOMGA/CB(3,12),POIDS(12),DLA(21,6,12),DLG(15,3,12),
     +           PHI(3,11,12),RA(12),ACON(3,12),BMIX(4,12),PVEC(3,12),
     +           GLAM(4,12,12),GM(4,12,12),TDG(15,15),INDEP
      DATA NPERMU/1,2,3, 13,14,15, 25,26,27, 37,38, 42,43, 47,48,
     +            4,5,6, 16,17,18, 28,29,30, 39,40, 44,45, 49,50,
     + 7,8,9,10,11,12, 19,20,21,22,23,24, 31,32,33,34,35,36, 41,46,51/
C
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 51 * NBREMO * NDSM
      NSTOC  = - 1
      IF(NOCAL-1)1,1,2
    1 NINDI  = 2
      LSUR   = NBREMO * (NDSM * 10 * 12)
      RETURN
    2 IF(INDS)3,3,5
    3 X21 = X(2) - X(1)
      X31 = X(3) - X(1)
      Y21 = Y(2) - Y(1)
      Y31 = Y(3) - Y(1)
      DELTA = X21*Y31-X31*Y21
C  CALCUL DE TRANSPOSEE DE [D]*[A] ARGYRIS-BERNADOU (CF. 3.1.22)
C    '     '     '       ' [D]*[A] GANEV.
C    '     '     '       ' [BG]                     (CF. 3.1.22)
      CALL CADAGA(X,Y,2,TDG)
C
C  REMPLIR LE COMMON GEOMGA.(GEOMETRIE DIFFERENTIELLE GANEV).
C      BOUCLE SUR LES NOEUDS D'INTEGRATION.
          INDEP    = 0
          DO 4 IN  = 1,12
C      ON RECUPERE LE POIDS ET LES COORDONNEES BARYC. DU IN-EME NOEUD
          CALL INTE12(CB(1,IN),POIDS(IN),IN)
          POIDS(IN) = .5D0 * POIDS(IN) * DABS(DELTA)
C      ARGYRIS LAMBDA ET SES DERIVEES [L; DXL; DYL; DXXL; DXYL; DYYL]
C      GANEV   LAMBDA ET SES DERIVEES [L; DXL; DYL]
          CALL CADLAM(CB(1,IN),DLA(1,1,IN),DLG(1,1,IN),5)
C      ON RECUPERE LA CARTE
          IF(INDEP.EQ.1) GO TO 4
          XI  = CB(1,IN) * X(1) + CB(2,IN) * X(2) + CB(3,IN) * X(3)
          YI  = CB(1,IN) * Y(1) + CB(2,IN) * Y(2) + CB(3,IN) * Y(3)
          CALL CARTFI(XI,YI,PHI(1,1,IN),INDEP)
C      APPEL CALGEO GEOMETRIE DIFFERENTIELLE
          CALL CALGEO(PHI(1,1,IN),RA(IN),ACON(1,IN),BMIX(1,IN),
     +                PVEC(1,IN),GLAM(1,1,IN),GM(1,1,IN),ACOV,BCOV)
    4     CONTINUE
       INDS   = 2
    5 CONTINUE
C
C  BOUCLE SUR LES NDSM CAS DE CHARGES ET SUR LES NOEUDS D INTEGRATION
C
      DO 17 K     = 1 , NDSM
         DO 15 IN = 1,12
         J        = 10 * (IN-1)
C
C  CALCUL DE TRANSPOSEE [F] . (CF. BERNADOU 5.4.2)
C
      CALL AZEROD(12,1,1,F)
C  [F] : CONTRIBUTION DE LA DENSITE VOLUMIQUE. (TAR(1),(2),(3);(11)..)
      DO 8 I = 1 , 3
      COE    = SUR( K , I + J )
      IF(COE . EQ . 0.D0) GO TO 8
      COE  = COE * RA(IN) * PHI(1,11,IN)
      F(1) = F(1)+COE* ( ACON(1,IN)*PHI(I,2,IN)+ACON(2,IN)*PHI(I,3,IN) )
      F(4) = F(4)+COE* ( ACON(2,IN)*PHI(I,2,IN)+ACON(3,IN)*PHI(I,3,IN) )
      F(7) = F(7)+COE * PVEC(I,IN)
    8 CONTINUE
C  [F] : CONTRIBUTION DES PRESSIONS (NORMALES) AMONT ET AVAL.
      IF( SUR(K,4+J).EQ.0.D0 .AND. SUR(K,5+J).EQ.0.D0 ) GO TO 9
      SOMME  = SUR(K,4+J) + SUR(K,5+J)
      DIFFE  = SUR(K,4+J) - SUR(K,5+J)
      F(1)   = F(1) + DIFFE / 2.D0 * RA(IN) *
     +       ( PHI(2,11,IN) * ACON(1,IN) + PHI(3,11,IN) * ACON(2,IN) )
      F(4)   = F(4) + DIFFE / 2.D0 * RA(IN) *
     +       ( PHI(2,11,IN) * ACON(2,IN) + PHI(3,11,IN) * ACON(3,IN) )
      F(7)   = F(7) - RA(IN) * (     SOMME - PHI(1,11,IN) * DIFFE
     +        * ( BMIX(1,IN) + BMIX(4,IN) ) / 2.D0     )
    9 CONTINUE
C  [F] : CONTRIBUTION THERMIQUE (DIFF. TEMPERATURE ENTRE AMONT ET AVAL)
      IF(SUR(K,6+J).EQ.0 .AND. SUR(K,7+J).EQ.0) GO TO 14
      COE = SUR(K,9+J) * SUR(K,8+J) * PHI(1,11,IN) * RA(IN) /
     +      (  2.D0 * (1.D0-SUR(K,10+J))  )
      T1  = COE * ( SUR(K,6+J) + SUR(K,7+J) ) / 2.D0
      T2  = COE * ( SUR(K,6+J) - SUR(K,7+J) ) * PHI(1,11,IN) / 12.D0
      DO 13 I = 1 , 12
      DO 12 IBETA = 1 , 2
      I2          = 1 + 3 * (IBETA-1)
      F(I)        = F(I) + T1*GLAM(I2,I,IN) - T2*GM(I2,I,IN)
      DO 11 NETA  = 1 , 2
      I3          = NETA + 2 * (IBETA-1)
      I4          = IBETA + 2 * (NETA-1)
      I5          = 1 + 3 * (NETA-1)
      F(I)        = F(I) + T2 * (   2.D0 * BMIX(I3,IN) * GLAM(I4,I,IN)
     +            - BMIX(I2,IN) * GLAM(I5,I,IN)   )
   11 CONTINUE
   12 CONTINUE
   13 CONTINUE
C
   14 CONTINUE
C            AIRE * POIDS * [F]
                 DO 144 M = 1,12
  144            F(M)     = POIDS(IN) * F(M)
C
C  CALCUL DU NOYAU EN 3 PARTIES (CF. BERNADOU 3.2.11)
C
      IF (IN .EQ. 1) THEN
           CALL ATB0D(1,3,15,F(1),DLG(1,1,IN),BNOY( 1))
           CALL ATB0D(1,3,15,F(4),DLG(1,1,IN),BNOY(16))
           CALL ATB0D(1,6,21,F(7),DLA(1,1,IN),BNOY(31))
      ELSE
           CALL ATB1D(1,3,15,F(1),DLG(1,1,IN),BNOY( 1))
           CALL ATB1D(1,3,15,F(4),DLG(1,1,IN),BNOY(16))
           CALL ATB1D(1,6,21,F(7),DLA(1,1,IN),BNOY(31))
      END IF
C
   15 CONTINUE
C
C  CALCUL DU SEGOND MEMBRE EN 3 PARTIES.
C
        CALL AB0D(1,15,15,BNOY( 1),TDG,BLOC1)
        CALL AB0D(1,15,15,BNOY(16),TDG,BLOC2)
        CALL AB0D(1,21,21,BNOY(31),TDA,BLOC3)
C  RANGEMENT PAR NOEUD (D.L) VIA PERMUTATION (NPERMU)
      DO 16 M  = 1,15
         M1       = NPERMU(M)
         M2       = NPERMU(M + 15)
         BE(K,M1) = BLOC1(M)
         BE(K,M2) = BLOC2(M)
   16 CONTINUE
      DO 18 M = 1,21
         M3       = NPERMU(M + 30)
         BE(K,M3) = BLOC3(M)
   18 CONTINUE
C FIN BOUCLE SUR CAS DE CHARGES.
   17 CONTINUE
      END
