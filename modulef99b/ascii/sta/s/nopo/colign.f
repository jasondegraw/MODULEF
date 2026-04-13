      SUBROUTINE COLIGN(M,NLDM,NMNOEL,NPOINT,COORPO,LIGNES,INTER,RAISON,
     +                  COORLI,ICENTR,FONINT,FFRONT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P. COLIGN
C                       -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FORMATION DES LIGNES DU MAILLAGE
C ----
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER TABLEAU DE TRAVAIL
C NLDM   : NOMBRE DE LIGNES DE MAILLAGE
C NMNOEL : NOMBRE MAXIMUM DE NOEUDS D UNE LIGNE
C NPOINT : NOMBRE DE POINTS CARACTERISTIQUES DU MAILLAGE
C COORPO : TABLEAU DES COORDONNEES DES POINTS
C LIGNES : TABLEAU CONTENANT LA DESCRIPTION DES LIGNES :
C          NOMBRE DE NOEUDS -- LES 2 EXTREMITES -- FRONTIERE
C          NUMERO DE LA COURBE ( PROJECTION )
C INTER  : NUMERO DES POINTS  INTERMEDIAIRES DONNES A LA MAIN
C          DE 1 A NDLM : ADRESSES
C          A L'ADRESSE : NUMERO DE POINTS
C RAISON : RAISON DE LA REPARTITION DES POINTS SUR LA LIGNE
C PARAMETRES RESULTATS :
C ----------------------
C COORLI : TABLEAU DES COORDONNEES DES NOEUDS DES LIGNES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1983
C ....................................................................
      REAL AX,AY,R
      DIMENSION M(*),COORPO(2,*),LIGNES(5,*),COORLI(2,NMNOEL,*),
     +          RAISON(*),INTER(*),ICENTR(*)
      LOGICAL FONINT
      EXTERNAL FFRONT
      EXTERNAL ATANG
      REAL ATANG
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      PI2=2. * 3.141592653
      DO 31 NL=1,NLDM
         NOELIG = LIGNES(1,NL)
         NFFRON = LIGNES(5,NL)
         IF ( NFFRON .GT. 0 ) NFFRON = LIGNES(4,NL)
C
C    LES COORDONNEES DES NOEUDS DE LA LIGNE SELON NFFRON
C    ---------------------------------------------------
         NEXTR1 = LIGNES(2,NL)
         NEXTR2 = LIGNES(3,NL)
         RAISOM = RAISON(NL)
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,100) NL,
     +                      (LIGNES(J,NL),J=1,5),RAISOM
         NC=2
         COORLI(1,1,NL) = COORPO(1,NEXTR1)
         COORLI(2,1,NL) = COORPO(2,NEXTR1)
         IF(NFFRON.NE.-1) GO TO 13
         IF(NOELIG.LE.2)  GO TO 13
         NC=NOELIG-2
         IDEC = INTER(NL) - 1
         DO 12 I=1,NC
            N = INTER(IDEC+I)
            IP1 = I + 1
            COORLI(1,IP1,NL) = COORPO(1,N)
            COORLI(2,IP1,NL) = COORPO(2,N)
   12    CONTINUE
         NC = NOELIG
   13    COORLI(1,NC,NL) = COORPO(1,NEXTR2)
         COORLI(2,NC,NL) = COORPO(2,NEXTR2)
C
C    CALCUL DES COORDONNEES DE LA LIGNE LORSQUE NOELIG >2
C
         IF ( NOELIG .LE.  2 ) GO TO 30
         IF ( NFFRON .EQ. -1 ) GO TO 30
C
C     DROITE ET COURBE(CALCUL DES COORDONNEES DES NOEUDS DE LA CORDE)
C
         X1  = COORLI(1,1,NL)
         Y1  = COORLI(2,1,NL)
         X2  = COORLI(1,2,NL)
         Y2  = COORLI(2,2,NL)
C
         IF ( NFFRON .NE. - 2 .AND. NFFRON .NE. - 3 ) GO TO 23
C
C     CALCUL DU RAYON DU CERCLE CENTRE A L ORIGINE ET PASSANT PAR
C     (X1,Y1),(X2,Y2)
C     SI L UN DES POINTS EST SUR L AXE DES X LE RAYON EST EGAL A
C     L ABCISSE DE CE POINT
C
         IF ( NFFRON  .EQ. - 2 ) THEN
            XDEC = 0.
            YDEC = 0.
         ELSE
            XDEC = COORPO(1,ICENTR(NL))
            YDEC = COORPO(2,ICENTR(NL))
         END IF
C
         XX1 = X1 - XDEC
         XX2 = X2 - XDEC
         YY1 = Y1 - YDEC
         YY2 = Y2 - YDEC
C
         R = 0.5*( XX1**2 + YY1**2 + XX2**2 + YY2**2)
         R = SQRT(R)
C     ANGLE TOTAL DE ROTATION
C         AX = XX1 / R
C         IF ( AX .GT. 1.D0 ) AX = 1.
C         AY = XX2 / R
C         IF ( AY .GT. 1.D0 ) AY = 1.
C         PHI1 = ACOS(AX)
C         IF ( YY1 .LT. 0.D0 ) PHI1 = PI2-PHI1
C         PHI  = ACOS(AY)
C         IF ( YY2 .LT. 0.D0 ) PHI  = PI2-PHI
         PHI1=ATANG(YY1/R,XX1/R)
         PHI =ATANG(YY2/R,XX2/R)
         PHI = PHI-PHI1
         IF ( PHI .LT. 0 ) PHI = PHI+PI2
         IF ( ABS(RAISOM-1.) .GT. 1.E-03 ) GO TO 21
C
C    NOEUDS EQUIDISTANTS SUR L ARC DE CERCLE
C    ---------------------------------------
         PHI = PHI / (NOELIG-1)
         N   = NOELIG-2
         DO 20 I=1,N
            IP1 = I + 1
            COORLI(1,IP1,NL) = R * COS(PHI1+I*PHI) + XDEC
            COORLI(2,IP1,NL) = R * SIN(PHI1+I*PHI) + YDEC
   20    CONTINUE
         GO TO 27
C
C    NOEUDS EN PROGRESSION GEOMETRIQUES SUR L ARC DE CERCLE
C    ------------------------------------------------------
   21    PHI     = PHI * (1.-RAISOM) / ( 1.-RAISOM ** (NOELIG-1) )
         N       = NOELIG - 2
         DO 22 I = 1,N
            PHI1    = PHI1 + PHI * (RAISOM ** (I-1))
            IP1 = I + 1
            COORLI(1,IP1,NL) = R * COS(PHI1) + XDEC
            COORLI(2,IP1,NL) = R * SIN(PHI1) + YDEC
   22    CONTINUE
         GO TO 27
C
   23    IF ( ABS(RAISOM-1.) .GT. 1.E-03 ) GO TO 25
C
C    NOEUDS EQUIDISTANTS
C    -------------------
         N      = NOELIG-1
         DELTAX = (X2-X1) / N
         DELTAY = (Y2-Y1) / N
         N      = N-1
         DO 24 I=1,N
            IP1 = I + 1
            COORLI(1,IP1,NL) = X1 + I*DELTAX
            COORLI(2,IP1,NL) = Y1 + I*DELTAY
   24    CONTINUE
         GO TO 27
C
C    NOEUDS EN PROGRESSION GEOMETRIQUE
C    ---------------------------------
   25    RAISO1 = 1.-RAISOM
         AY     = RAISO1/(1.-RAISOM**(NOELIG-1))
         AX     = (X2-X1)*AY
         AY     = (Y2-Y1)*AY
         X0     = X1
         Y0     = Y1
         N      = NOELIG-2
         DO 26 I=1,N
            X0 = X0 + AX*(RAISOM**(I-1))
            Y0 = Y0 + AY*(RAISOM**(I-1))
            IP1 = I + 1
            COORLI(1,IP1,NL) = X0
            COORLI(2,IP1,NL) = Y0
   26    CONTINUE
C
C    MISE A JOUR DES COORDONNEES DU DERNIER NOEUD DE LA LIGNE
C    --------------------------------------------------------
   27    COORLI(1,NOELIG,NL) = X2
         COORLI(2,NOELIG,NL) = Y2
         IF ( NFFRON ) 30,30,28
C
C    PROJECTION DES NOEUDS DE LA CORDE SUR LA COURBE NFFRON
C    ------------------------------------------------------
   28    N = NOELIG-2
         DO 29 I=1,N
C           LES NOEUDS A PROJETER
            IP1 = I + 1
            X3 = COORLI(1,IP1,NL)
            Y3 = COORLI(2,IP1,NL)
            CALL PROLIG(M,X0,Y0,X1,Y1,X2,Y2,X3,Y3,NFFRON,IP1,NL,
     +         FONINT,FFRONT)
            COORLI(1,IP1,NL) = X0
            COORLI(2,IP1,NL) = Y0
   29    CONTINUE
   30    CONTINUE
         IF ( IMPRE .GT. 3 ) WRITE (IMPRIM,200) (I,COORLI(1,I,NL),
     +   COORLI(2,I,NL)
     +                           ,I=1,NOELIG)
   31 CONTINUE
C
C 100 FORMAT(79('-'),/,' LINE DESCRIPTION          : ',I6,/1X,78('-'),/,#GB
C    +' | NUMBER OF |    END-POINTS    | REFERENCE |  TYPE  |  RATIO    #GB
C    +   |',/,' | NODES    |    1   |     2   |           |        |    #GB
C    +           |',/,1X,68('-'),/,                                     #GB
C    +' | ',I6,'    | ',I6,4X,I6,' | ',I6,'    | ',I6,' | ',G12.5,' |   #GB
C    +')                                                                #GB
C 200 FORMAT(' POINT COORDONATES :',/,(' POINT :',3(I4,2G12.5,2X)))     #GB
C
  100 FORMAT(79('-'),/,' DESCRIPTION DE LA LIGNE : ',I6,/1X,78('-'),/,  #F
     +' | NOMBRE DE |    EXTREMITES    | REFERENCE |  TYPE  |  RAISON   #F
     +   |',/,' | NOEUDS    |    1   |     2   |           |        |   #F
     +           |',/,1X,68('-'),/,                                     #F
     +' | ',I6,'    | ',I6,4X,I6,' | ',I6,'    | ',I6,' | ',G12.5,' |   #F
     +')                                                                #F
  200 FORMAT(' COORDONNEES DES POINTS :',/,(' POINT :',3(I4,2G12.5,2X)))#F
C
      END
