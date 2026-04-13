      SUBROUTINE ER3C2Y(NNO,NPO,X,Y,Z,NPI,IJT,POIDS,VP1,NBAR,
     +                  VDPQ2,VDPQ1,NOTELM,NDSDE,LVOL,VOL,ELAS,AE,LVECT,
     +                  DELTA,DF,DFINV,XINT,YINT,ZINT,A2)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR
C  ---     D UN ELEMENT  HEXA3Q2D OU HEXA3Q2C ISOTROPE OU ORTHOTROPE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  NNO         : NOMBRE DE NOEUDS DE L ELEMENT
C  NPO         : NOMBRE DE POINTS DE L ELEMENT
C  X,Y,Z       : COORDONNEES DES NOEUDS DE L ELEMENT
C  NPI         : NOMBRE DE POINTS  D INTEGRATION  SUR LE VOLUME
C  IJT         : PERMUTATION
C  POIDS       : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  VP1         : VALEURS DES  DES POL DE BASE
C  NBAR        : NUMERO DU BARYCENTRE
C  VDPQ2       : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  VDPQ1       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C                AUX POINTS D INTEGRATION
C  NOTELM      : OPTION DE TRAITEMENT DU VOLUME
C  VOL         : MATRICE DE L ELASTICITE SI NOTEL<-1
C                VOL(1)=MODULE YOUNG VOL(2)=COEFFICIENT DE POISSON SINON
C  ELAS        : MATRICE DE L ELASTICITE
C  LVOL        : NOMBRE DE MOTS DU TABLEAU VOL
C  LTRAV       : NOMBRE DE MOTS DU TABLEAU TRAV
C  TRAV        : TABLEAU DE TRAVAIL
C  LVECT       : LONGUEUR MAXIMUM DES VECTEURS
C  DELT
C  DF
C  DFINV
C  XINT,YINT,ZINT
C  A2
C  PARAMETRES RESULTATS :
C  --------------------
C  AE          : MATRICE ELEMENTAIRE DE RAIDEUR STOCKEE SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  : MARINA VIDRASCU INRIA 1989
C  ..................................................................
      DIMENSION NOTELM(LVECT,*),XINT(LVECT,NPI),YINT(LVECT,NPI),
     +          ZINT(LVECT,NPI)
      REAL X(LVECT,NPO),Y(LVECT,NPO),Z(LVECT,NPO)
      DOUBLE PRECISION POIDS(NPI),AE(LVECT,*),VP1(NNO,NPI),
     +           VDPQ1(3,NPO,NPI),VDPQ2(3,NNO,NPI),DELTA(LVECT,NPI),
     +           A2(LVECT,3,NNO,NPI),ELAS(9,LVECT),
     +           DFINV(LVECT,3,3),DF(LVECT,3,3) ,VOL(LVOL,LVECT)
      INTEGER IJT( *)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,NN(1020)
      NM=NNO*3*(NNO*3+1)/2
      CALL AZEROD(1,LVECT,NM,AE)
      IF(INDICV) 7,7,8
7        IF (ABS(NOTELM(1,1)) .GE. 20) THEN
          INDICE = 2
         ELSE
          INDICE = 1
         END IF
      CALL FONBAS(3,3,NNO,NPO,NPI,VP1,VP1,VDPQ2,VDPQ1,X,Y,Z,
     +            A2,XINT,YINT,ZINT,DELTA,DFINV,DF,INDICE,LVECT)
       INDICV=1
8     IF ( (NOTELM(1,1)) .EQ. 20 . OR . NOTELM(1,1) .EQ.-21 ) THEN
C
       LVAL1 = 1
       CALL SPUVEL('ELAS',NDSDE,XINT(1,NBAR),YINT(1,NBAR),
     +              ZINT(1,NBAR),LVAL1,LVOL,LVECT,VOL,1)
      ENDIF
         IF(NOTELM(1,1) .GT. 0) THEN
C           --------------
            DO 13 LV =1,LVECT
               XMU   = VOL(1,LV)/(2.*(1.+VOL(2,LV)))
               XLAM  = VOL(1,LV)*VOL(2,LV)/((1.+VOL(2,LV))*
     +                 (1.-2.*VOL(2,LV)))
               ELAS(1,LV) = XLAM + 2. * XMU
               ELAS(3,LV) = XLAM + 2. * XMU
               ELAS(6,LV) = XLAM + 2. * XMU
               ELAS(2,LV) = XLAM
               ELAS(4,LV) = XLAM
               ELAS(5,LV) = XLAM
               ELAS(7,LV) = XMU
               ELAS(8,LV) = XMU
               ELAS(9,LV) = XMU
13           CONTINUE
C
        END IF
C       LES BLOCS DIAGONAUX
C       -------------------
        DO 9 J = 1,NNO
        DO 9 I = 1,J
C
C          BLOC 11
C          -------
           II = MIN(IJT(I),IJT(J))
           JJ = MAX(IJT(I),IJT(J))
           K1 = JJ*(JJ-1)/2+II
C
C          BLOC 22
C          -------
           II = MIN(IJT(NNO+I),IJT(NNO+J))
           JJ = MAX(IJT(NNO+I),IJT(NNO+J))
           K2  = JJ*(JJ-1)/2+II
C
C          BLOC 33
C          -------
           II = MIN(IJT(2*NNO+I),IJT(2*NNO+J))
           JJ = MAX(IJT(2*NNO+I),IJT(2*NNO+J))
           K3  = JJ*(JJ-1)/2+II
           DO 1 L  = 1,NPI
           DO 1 LV = 1,LVECT
              AE(LV,K1) = AE(LV,K1)+POIDS(L)/DELTA(LV,L)*(
     +                    ELAS(1,LV) * A2(LV,1,I,L) * A2(LV,1,J,L) +
     +                    ELAS(7,LV) * A2(LV,2,I,L) * A2(LV,2,J,L) +
     +                    ELAS(9,LV) * A2(LV,3,I,L) * A2(LV,3,J,L) )
              AE(LV,K2) = AE(LV,K2)+POIDS(L)/DELTA(LV,L)*(
     +                    ELAS(7,LV) * A2(LV,1,I,L) * A2(LV,1,J,L) +
     +                    ELAS(3,LV) * A2(LV,2,I,L) * A2(LV,2,J,L) +
     +                    ELAS(8,LV) * A2(LV,3,I,L) * A2(LV,3,J,L) )
              AE(LV,K3) = AE(LV,K3)+POIDS(L)/DELTA(LV,L)*(
     +                    ELAS(9,LV) * A2(LV,1,I,L) * A2(LV,1,J,L) +
     +                    ELAS(8,LV) * A2(LV,2,I,L) * A2(LV,2,J,L) +
     +                    ELAS(6,LV) * A2(LV,3,I,L) * A2(LV,3,J,L) )
 1         CONTINUE
 9     CONTINUE
C
C       LES BLOCS EXTRA-DIAGONAUX
C       -------------------------
        DO 10 J = 1,NNO
        DO 10 I = 1,NNO
C
C          BLOC 12
C          -------
           II = MIN(IJT(I),IJT(NNO+J))
           JJ = MAX(IJT(I),IJT(NNO+J))
           K1 = JJ*(JJ-1)/2+II
C
C          BLOC 13
C          -------
           II = MIN(IJT(I),IJT(2*NNO+J))
           JJ = MAX(IJT(I),IJT(2*NNO+J))
           K2  = JJ*(JJ-1)/2+II
C
C          BLOC 23
C          -------
           II = MIN(IJT(NNO+I),IJT(2*NNO+J))
           JJ = MAX(IJT(NNO+I),IJT(2*NNO+J))
           K3  = JJ*(JJ-1)/2+II
           DO 4 L  = 1,NPI
           DO 4 LV = 1,LVECT
              AE(LV,K1) = AE(LV,K1)+POIDS(L)/DELTA(LV,L)*(
     +                    ELAS(7,LV) * A2(LV,2,I,L) * A2(LV,1,J,L) +
     +                    ELAS(2,LV) * A2(LV,1,I,L) * A2(LV,2,J,L) )
              AE(LV,K2) = AE(LV,K2)+POIDS(L)/DELTA(LV,L)*(
     +                    ELAS(9,LV) * A2(LV,3,I,L) * A2(LV,1,J,L) +
     +                    ELAS(4,LV) * A2(LV,1,I,L) * A2(LV,3,J,L) )
              AE(LV,K3) = AE(LV,K3)+POIDS(L)/DELTA(LV,L)*(
     +                    ELAS(8,LV) * A2(LV,3,I,L) * A2(LV,2,J,L) +
     +                    ELAS(5,LV) * A2(LV,2,I,L) * A2(LV,3,J,L) )
  4        CONTINUE
 10     CONTINUE
       END
