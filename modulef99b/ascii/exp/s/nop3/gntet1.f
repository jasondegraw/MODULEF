      SUBROUTINE GNTET1(MU,C,INDIK,JDIK,M,MT,N1,N2,NB,X,Y,H,E,F,G,NUMAT,
     +                  ITYP,IOPT,JOPT,NOPT,IMPR,IK,NDSD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP GNTET1 (GEL3D1) : GENERATION DES ELEMENTS
C  ------------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  N1,N2,NB,X,Y,H,E,F,G,NUMAT,ITYP,IOPT,JOPT,NOPT : IDEM A GEL3D1
C  IK : NOMBRE DE SOMMETS DE L  ELEMENT  (CALCULE DANS GEL3D1)
C  M  : NOMBRE DE NOEUDS                 ( ' )
C  MT : NOMBRE D ELEMENTS                ( ' )
C  PARAMETRES DE SORTIE :
C  --------------------
C  MU    : TABLEAU MU(IK,MT)  NUMERO DES SOMMETS DES ELEMENTS
C  C     : TABLEAU C(3,M) COORDONNEES DES NOEUDS
C  INDIK : TABLEAU INDIK(M)  NUMERO DE REFERENCE DES NOEUDS
C  JDIK  : TABLEAU JDIK(MT)  NUMERO DE SOUS DOMAINE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : MARROCCO.A  IRIA.LABORIA     JAN 1978
C  .....................................................................
      DIMENSION MU(IK,*),C(3,*),INDIK(*),JDIK(*),X(*),Y(*),H(*),
     +          NUMAT(*),ITYP(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      EXTERNAL E,F,G
C
C    GENERATION D UN MAILAGE TRIDIMENSIONNEL ( HEX(PENT TETR)AEDRES )
C    A PARTIR D UN MAILLAGE STYLE DIFFERENCES FINIES DANS LE PLAN XOY
C    ==> REMPLIR LES TABLEAUX RESULTATS : MU C INDIK JDIK
C    -----------------------------------------------------------------
      NB1  = NB + 1
      N1N2 = N1 * N2
      N1M1 = N1 - 1
      N2M1 = N2 - 1
      M1M2 = N1M1 * N2M1
C    -----------------------------------------------------------------
      IF ( IMPR .GT. 0 ) THEN
C     ------   IMPRESSION DES DONNEES  -------------
         WRITE (IMPRIM,5000) N1,N2,NB,IOPT,JOPT,NOPT
         IF ( IOPT .LT. 0 ) THEN
            WRITE (IMPRIM,5049)
            DO 500 K=1,NB1
               IND=(K-1)*N1N2
               DO 500 J=1,N2
                  J1=(J-1)*N1+IND
              WRITE (IMPRIM,5101) (I,J,K,X(J1+I),Y(J1+I),H(J1+I),I=1,N1)
  500       CONTINUE
         ELSE IF ( IOPT .EQ. 0 ) THEN
            WRITE (IMPRIM,5201) X(1)
            WRITE (IMPRIM,5202) Y(1)
            WRITE (IMPRIM,5203) H(1)
         ELSE IF ( IOPT .EQ. 1 ) THEN
            WRITE (IMPRIM,5301) (X(I),I=1,N1)
            WRITE (IMPRIM,5302) (Y(I),I=1,N2)
            WRITE (IMPRIM,5203) H(1)
         ELSE IF ( IOPT .EQ. 2 ) THEN
            WRITE (IMPRIM,5301) (X(I),I=1,N1)
            WRITE (IMPRIM,5302) (Y(I),I=1,N2)
            WRITE (IMPRIM,5303) (H(I),I=1,NB1)
         ELSE IF ( IOPT .EQ. 3 ) THEN
            WRITE (IMPRIM,5203) H(1)
         ELSE IF ( IOPT .EQ. 4 ) THEN
            WRITE (IMPRIM,5303) (H(I),I=1,NB1)
         ELSE IF ( IOPT .EQ. 5 ) THEN
            WRITE (IMPRIM,5201) X(1)
            WRITE (IMPRIM,5202) Y(1)
         ELSE IF ( IOPT .EQ. 6 ) THEN
            WRITE (IMPRIM,5301) (X(I),I=1,N1)
            WRITE (IMPRIM,5302) (Y(I),I=1,N2)
         END IF
         IF ( IOPT .EQ. 3 .OR. IOPT .EQ. 4 .OR. IOPT .EQ. 7 ) THEN
            WRITE (IMPRIM,5050)
            DO 340 J=1,N2
               J1=(J-1)*N1
               WRITE (IMPRIM,5100) (I,J,X(J1+I),Y(J1+I),I=1,N1)
  340       CONTINUE
         END IF
C        ------  IMPRESSION DU TABLEAU NUMAT  ------
         IF ( JOPT .GT. 0 ) THEN
            IM = 1
            IF ( JOPT .EQ. 2 ) THEN
               WRITE (IMPRIM,5500)
               WRITE (IMPRIM,5300) (ITYP(I),I=1,NB)
               DO 18 I=1,NB
   18             IM = MAX(IM,ITYP(I))
            END IF
            IF ( JOPT .EQ. 1  .OR.  JOPT .EQ. 2 ) THEN
               DO 19 K=1,IM
                  WRITE (IMPRIM,5200) K
                  DO 19 IJ=1,N2M1
                     J=N2-IJ
                     IND=(K-1)*M1M2+N1M1*(J-1)
                     WRITE (IMPRIM,5300) (NUMAT(IND+I),I=1,N1M1)
   19          CONTINUE
            END IF
            IF ( JOPT .EQ. 4 ) THEN
               WRITE (IMPRIM,5500)
               WRITE (IMPRIM,5300) (ITYP(I),I=1,NB)
               DO 16 I=1,NB
   16             IM = MAX(IM,ITYP(I))
            END IF
            IF ( JOPT .GE. 3 ) THEN
               KOP = MOD(NOPT,2)
               DO 17 K=1,IM
                  WRITE (IMPRIM,5200) K
                  DO 17 IJ=1,N2M1
                     J   = N2 - IJ
                     IND = ((K-1)*M1M2+N1M1*(J-1))*2
                     IF ( KOP .NE. 1 ) THEN
                        WRITE (IMPRIM,5300) (NUMAT(IND+2*I),I=1,N1M1)
                        WRITE (IMPRIM,5300) (NUMAT(IND+2*I-1),I=1,N1M1)
                     ELSE
                        WRITE (IMPRIM,5300) (NUMAT(IND+2*I-1),I=1,N1M1)
                        WRITE (IMPRIM,5300) (NUMAT(IND+2*I),I=1,N1M1)
                     END IF
   17          CONTINUE
            END IF
         END IF
      END IF
C
C    CALCUL DU NOMBRE DE SOUS DOMAINES
C    ---------------------------------
      IF(JOPT.LT.0) NDSD = 1
      IF(JOPT.EQ.0) NDSD = 1
      IF(JOPT.LE.0) GOTO 20
      IM = 1
      IZ = 1
      IF(JOPT.GE.3) IZ = 2
      IF(MOD(JOPT,2).NE.0) GOTO 21
      DO 22 I = 1,NB
   22    IM = MAX(IM,ITYP(I))
   21 CONTINUE
      LNUM = (N1-1)*(N2-1)*IM*IZ
C    ON UTILISE JDIK COMME TABLEAU AUXILIAIRE
      CALL CNBSD(NUMAT,JDIK,LNUM,NDSD)
   20 CONTINUE
C
C    NUMEROTATION DES SOMMETS DES ELEMENTS : TABLEAU MU
C    -------------------------------------------------
      INUM = 0
      DO 2 K=1,NB
         IND = (K-1)*N1N2
         DO 2 J=1,N2M1
            J1 = (J-1)*N1 + IND
            J2 = J1 + N1
            DO 2 I=1,N1M1
               I1 = J1 + I
               I2 = I1 + 1
               I3 = J2 + I
               I4 = I3 + 1
               IF ( NOPT .EQ. 0 ) THEN
                  INUM = INUM + 1
                  MU(1,INUM) = I1
                  MU(2,INUM) = I2
                  MU(3,INUM) = I4
                  MU(4,INUM) = I3
                  MU(5,INUM) = I1 + N1N2
                  MU(6,INUM) = I2 + N1N2
                  MU(7,INUM) = I4 + N1N2
                  MU(8,INUM) = I3 + N1N2
               ELSE IF ( NOPT .EQ. 1 ) THEN
                  INUM = INUM + 1
                  MU(1,INUM) = I1
                  MU(2,INUM) = I4
                  MU(3,INUM) = I3
                  MU(4,INUM) = I1 + N1N2
                  MU(5,INUM) = I4 + N1N2
                  MU(6,INUM) = I3 + N1N2
                  INUM = INUM + 1
                  MU(1,INUM) = I1
                  MU(2,INUM) = I2
                  MU(3,INUM) = I4
                  MU(4,INUM) = I1 + N1N2
                  MU(5,INUM) = I2 + N1N2
                  MU(6,INUM) = I4 + N1N2
               ELSE IF ( NOPT .EQ. 2 ) THEN
                  INUM = INUM + 1
                  MU(1,INUM) = I1
                  MU(2,INUM) = I2
                  MU(3,INUM) = I3
                  MU(4,INUM) = I1 + N1N2
                  MU(5,INUM) = I2 + N1N2
                  MU(6,INUM) = I3 + N1N2
                  INUM = INUM + 1
                  MU(1,INUM) = I4
                  MU(2,INUM) = I3
                  MU(3,INUM) = I2
                  MU(4,INUM) = I4 + N1N2
                  MU(5,INUM) = I3 + N1N2
                  MU(6,INUM) = I2 + N1N2
               ELSE IF ( NOPT .EQ. 3  .OR.  NOPT .EQ. 4 ) THEN
                  IF ( NOPT .EQ. 4 ) THEN
                     IP2 = I3
                     IP3 = I2
                     I3 = I1
                     I2 = I4
                     I1 = IP3
                     I4 = IP2
                  END IF
C              ------  TETRAEDRE NUMERO 6L + 1  ------
                  INUM = INUM + 1
                  MU(1,INUM) = I4 + N1N2
                  MU(2,INUM) = I3
                  MU(3,INUM) = I4
                  MU(4,INUM) = I1
C              ------  TETRAEDRE NUMERO 6L + 2  ------
                  INUM = INUM + 1
                  MU(1,INUM) = I1
                  MU(2,INUM) = I3 + N1N2
                  MU(3,INUM) = I1 + N1N2
                  MU(4,INUM) = I4 + N1N2
C              ------  TETRAEDRE NUMERO 6L + 3  ------
                  INUM = INUM + 1
                  MU(1,INUM) = I3
                  MU(2,INUM) = I4 + N1N2
                  MU(3,INUM) = I3 + N1N2
                  MU(4,INUM) = I1
C              ------  TETRAEDRE NUMERO 6L + 4  ------
                  INUM = INUM + 1
                  MU(1,INUM) = I4 + N1N2
                  MU(2,INUM) = I2
                  MU(3,INUM) = I1
                  MU(4,INUM) = I4
C              ------  TETRAEDRE NUMERO 6L + 5  ------
                  INUM = INUM + 1
                  MU(1,INUM) = I1
                  MU(2,INUM) = I1 + N1N2
                  MU(3,INUM) = I2 + N1N2
                  MU(4,INUM) = I4 + N1N2
C              ------  TETRAEDRE NUMERO 6L + 6  ------
                  INUM = INUM + 1
                  MU(1,INUM) = I2
                  MU(2,INUM) = I2 + N1N2
                  MU(3,INUM) = I4 + N1N2
                  MU(4,INUM) = I1
               ELSE IF ( NOPT .EQ. 5 ) THEN
                  JUS = MOD(K+J+I,2) + 1
                  IF ( JUS .EQ. 1 ) THEN
C
C                    DECOMPOSITION DU TYPE 1
C                    -----------------------
                     INUM = INUM + 1
                     MU(1,INUM) = I3
                     MU(2,INUM) = I3 + N1N2
                     MU(3,INUM) = I1
                     MU(4,INUM) = I4
                     INUM = INUM + 1
                     MU(1,INUM) = I2
                     MU(2,INUM) = I2 + N1N2
                     MU(3,INUM) = I4
                     MU(4,INUM) = I1
                     INUM = INUM + 1
                     MU(1,INUM) = I4 + N1N2
                     MU(2,INUM) = I4
                     MU(3,INUM) = I2 + N1N2
                     MU(4,INUM) = I3 + N1N2
                     INUM = INUM + 1
                     MU(1,INUM) = I1 + N1N2
                     MU(2,INUM) = I3 + N1N2
                     MU(3,INUM) = I2 + N1N2
                     MU(4,INUM) = I1
                     INUM = INUM + 1
                     MU(1,INUM) = I4
                     MU(2,INUM) = I3 + N1N2
                     MU(3,INUM) = I1
                     MU(4,INUM) = I2 + N1N2
                  ELSE IF ( JUS .EQ. 2 ) THEN
C
C                   DECOMPOSITION DU TYPE 2
C                   -----------------------
                     INUM = INUM + 1
                     MU(1,INUM) = I1 + N1N2
                     MU(2,INUM) = I1
                     MU(3,INUM) = I3
                     MU(4,INUM) = I2
                     INUM = INUM + 1
                     MU(1,INUM) = I4 + N1N2
                     MU(2,INUM) = I4
                     MU(3,INUM) = I2
                     MU(4,INUM) = I3
                     INUM = INUM + 1
                     MU(1,INUM) = I3 + N1N2
                     MU(2,INUM) = I3
                     MU(3,INUM) = I4 + N1N2
                     MU(4,INUM) = I1 + N1N2
                     INUM = INUM + 1
                     MU(1,INUM) = I2 + N1N2
                     MU(2,INUM) = I4 + N1N2
                     MU(3,INUM) = I2
                     MU(4,INUM) = I1 + N1N2
                     INUM = INUM + 1
                     MU(1,INUM) = I4 + N1N2
                     MU(2,INUM) = I1 + N1N2
                     MU(3,INUM) = I3
                     MU(4,INUM) = I2
                  END IF
               END IF
    2 CONTINUE
C
C    CALCUL DES COORDONNEES DES NOEUDS
C    ---------------------------------
      DO 6 K=1,NB1
         IND = (K-1)*N1N2
         DO 6 J=1,N2
            J2 = (J-1)*N1
            J1 = J2+IND
            DO 6 I=1,N1
               I1 = J1+I
               IF ( IOPT .LT. 0 ) THEN
                  X0 = X(I1)
                  Y0 = Y(I1)
                  Z0 = H(I1)
               ELSE IF ( IOPT .EQ. 0 ) THEN
                  X0 = X(1)*FLOAT(I-1)
                  Y0 = Y(1)*FLOAT(J-1)
                  Z0 = H(1)*FLOAT(K-1)
               ELSE IF ( IOPT .EQ. 1 ) THEN
                  X0 = X(I)
                  Y0 = Y(J)
                  Z0 = H(1)*FLOAT(K-1)
               ELSE IF ( IOPT .EQ. 2 ) THEN
                  X0 = X(I)
                  Y0 = Y(J)
                  Z0 = H(K)
               ELSE IF ( IOPT .EQ. 3 ) THEN
                  I2 = J2+I
                  X0 = X(I2)
                  Y0 = Y(I2)
                  Z0 = H(1)*FLOAT(K-1)
               ELSE IF ( IOPT .EQ. 4 ) THEN
                  I2 = J2+I
                  X0 = X(I2)
                  Y0 = Y(I2)
                  Z0 = H(K)
               ELSE IF ( IOPT .EQ. 5 ) THEN
                  XH = X(1)*FLOAT(I-1)
                  YH = Y(1)*FLOAT(J-1)
               ELSE IF ( IOPT .EQ. 6 ) THEN
                  XH = X(I)
                  YH = Y(J)
               ELSE IF ( IOPT .EQ. 7 ) THEN
                  I2 = J2+I
                  XH = X(I2)
                  YH = Y(I2)
               END IF
               IF ( IOPT.EQ.5 .OR. IOPT.EQ.6 .OR. IOPT.EQ.7 ) THEN
                  X0 = E(I,J,XH,YH,K)
                  Y0 = F(I,J,XH,YH,K)
                  Z0 = G(I,J,XH,YH,K)
               END IF
               C(1,I1) = X0
               C(2,I1) = Y0
               C(3,I1) = Z0
    6 CONTINUE
C
C     REMPLISSAGE DU TABLEAU INDIK :
C         LA VALEUR SERA 0 POUR UN NOEUD INTERIEUR
C         LA VALEUR SERA >0 SI NOEUD FRONTIERE
C     --------------------------------------------
      DO 220 I=1,M
  220    INDIK(I) = 0
C
C     NUMEROTATION DES FACES
C     ----------------------
      IB = 1
      IND = (IB-1)*N1N2
      DO 210 J=1,N2
         J1 = (J-1)*N1+IND
         DO 210 I=1,N1
            I1 = J1+I
  210 INDIK(I1) = 5
      IND = NB*N1N2
      DO 211 J=1,N2
         J1 = (J-1)*N1+IND
         DO 211 I=1,N1
            I1 = J1+I
  211 INDIK(I1) = 6
      DO 212 IB=1,NB1
         IND = (IB-1)*N1N2
         DO 212 J=1,N2
            J1 = (J-1)*N1+IND
            I1 = J1+1
            INDIK(I1) = 1
            I1 = J1+N1
  212 INDIK(I1) = 2
      DO 213 IB=1,NB1
         IND = (IB-1)*N1N2
         J2 = N2M1*N1+IND
         DO 213 I=1,N1
            I1 = IND+I
            INDIK(I1) = 3
            I1 = J2+I
  213 INDIK(I1) = 4
C
C     NUMEROTATION DES ARETES
C     -----------------------
      DO 214 IB=1,NB1
         IND = (IB-1)*N1N2
         I1 = IND+1
         INDIK(I1) = 7
         I1 = IND+N1
         INDIK(I1) = 8
         IND = IND+N2M1*N1
         I1 = IND+1
         INDIK(I1) = 10
         I1 = IND+N1
         INDIK(I1) = 9
  214 CONTINUE
      IB = 1
      IND1 = (IB-1)*N1N2
      IND2 = NB*N1N2
      J1 = N2M1*N1+IND1
      J2 = N2M1*N1+IND2
      DO 215 I=1,N1
         I1 = IND1+I
         INDIK(I1) = 11
         I1 = J1+I
         INDIK(I1) = 13
         I1 = IND2+I
         INDIK(I1) = 15
         I1 = J2+I
  215 INDIK(I1) = 17
      DO 216 J=1,N2
         J1 = (J-1)*N1+IND1
         J2 = (J-1)*N1+IND2
         I1 = J1+1
         INDIK(I1) = 14
         I1 = J1+N1
         INDIK(I1) = 12
         I1 = J2+1
         INDIK(I1) = 18
         I1 = J2+N1
  216 INDIK(I1) = 16
C
C     NUMEROTATION DES COINS
C     ----------------------
      INDIK(1) = 19
      INDIK(N1) = 20
      I1 = N2M1*N1+1
      INDIK(I1) = 22
      INDIK(N1N2) = 21
      INDIK(IND2+1) = 23
      INDIK(IND2+N1) = 24
      INDIK(IND2+I1) = 26
      INDIK(IND2+N1N2) = 25
C
C     NUMEROTATION DU MATERIAU NUMERO DE SOUS DOMAINE
C      JOPT=<0 : PAS DE SOUS DOMAINES DIFFERENTS ==> JDIK(J)=-JOPT
C      JOPT=1  : BANDES IDENTIQUES EN MATERIAU
C      JOPT=2  : BANDES DE TYPE DIFFERENTS
C        IL DOIT DONC INDIQUER LE TYPE DE LA BANDE K  PAR  ITYP(K)
C        L'UTILISATEUR FOURNI LE TABLEAU NUMAT(N1-1,N2-1,NTYP)
C        LA NUMEROTATION DU MATERIAU SE FAIT PAR TRIANGLE
C      JOPT=3  : BANDES IDENTIQUES EN MATERIAU    NUMAT(2*(N1-1),N2-1)
C      JOPT=4  : BANDES DE TYPES DIFFERENTS
C           TABLEAUX ITYP(NB),NUMAT(2*(N1-1),N2-1,NTYP)
C
      NT=1
      IF ( JOPT .LE. 0 ) THEN
         DO 310 J=1,MT
  310       JDIK(J) = -JOPT
      ELSE IF ( JOPT .LE. 2 ) THEN
         IF(NOPT.GE.1) NT = 2
         IF(NOPT.GE.3) NT = 6
         IF(NOPT.EQ.5) NT = 5
         DO 311 K=1,NB
            IND = (K-1)*M1M2
            NTYP = 1
            IF(JOPT.EQ.2) NTYP = ITYP(K)
            DO 311 J = 1,N2M1
               JB = N1M1*(J-1)
               J1 = JB+IND
               DO 311 I=1,N1M1
                  I1 = (J1+I-1)*NT
                  IBU = (NTYP-1)*M1M2+JB+I
                  IMAT = NUMAT(IBU)
                  DO 311 IJK=1,NT
                     JJ = I1+IJK
                     JDIK(JJ) = IMAT
  311    CONTINUE
      ELSE IF ( JOPT .GT. 2 ) THEN
         NT = 6
         IF(NOPT.LE.2) NT = 2
         NT2 = NT/2
         DO 321 K=1,NB
            IND = (K-1)*M1M2
            NTYP = 1
            IF(JOPT.EQ.4) NTYP = ITYP(K)
            DO 321 J=1,N2M1
               JB = 2*N1M1*(J-1)
               J1 = N1M1*(J-1)+IND
               DO 321 I=1,N1M1
                  I1 = (J1+I-1)*NT
                  IBU = 2*(NTYP-1)*M1M2+JB
                  IC = IBU+2*I-1
                  IMAT = NUMAT(IC)
                  IC = IC+1
                  IMAT1 = NUMAT(IC)
                  DO 321 IJK=1,NT2
                     JJ = I1+IJK
                     JDIK(JJ) = IMAT
                     JJ = JJ+NT2
                     JDIK(JJ) = IMAT1
  321    CONTINUE
      END IF  
C
C5000 FORMAT(/' NUMBER OF POINTS IN X             (NX) : ',I6/          #GB
C    +        ' NUMBER OF POINTS IN Y             (NY) : ',I6/          #GB
C    +        ' NUMBER OF BANDS                   (NB) : ',I6/          #GB
C    +        ' GENERATION OPTION               (IOPT) : ',I6/          #GB
C    +        ' NUMBERING OPTION OF THE D.S.    (JOPT) : ',I6/          #GB
C    +        ' SPLITTING OPTION                (NOPT) : ',I6/)         #GB
C5049 FORMAT(/' INITIAL COORDINATES GIVEN : X Y H DE I,J,K '/)          #GB
C5100 FORMAT(2(1X,I3,I3,' : ',E11.4,1X,E11.4,4X))                       #GB
C5101 FORMAT(1X,I3,I3,I3,' : ',E11.4,1X,E11.4,1X,E11.4,4X)              #GB
C5201 FORMAT(' STEP IN X   (X(1)) : ',E11.4)                            #GB
C5202 FORMAT(' STEP IN Y   (Y(1)) : ',E11.4)                            #GB
C5203 FORMAT(' STEP IN Z   (H(1)) : ',E11.4)                            #GB
C5301 FORMAT(/' ABSCISSIS OF POINTS   (X(*)) : '/(1X,6E11.4))           #GB
C5302 FORMAT(/' ORDINATES OF POINTS   (Y(*)) : '/(1X,6E11.4))           #GB
C5303 FORMAT(/' HEIGHTS OF POINTS     (H(*)) : '/(1X,6E11.4))           #GB
C5300 FORMAT(1X,20I3)                                                   #GB
C5200 FORMAT(/' ARRAY NUMAT OF TYPE ',I6,' :'/)                         #GB
C5500 FORMAT(/' TYPE OF BANDS : '/)                                     #GB
C5050 FORMAT(/' INITIAL COORDINATES GIVEN : X Y DE I,J '/)              #GB
C 
 5000 FORMAT(/' NOMBRE DE POINTS EN X             (NX) : ',I6/          #F
     +        ' NOMBRE DE POINTS EN Y             (NY) : ',I6/          #F
     +        ' NOMBRE DE BANDES                  (NB) : ',I6/          #F
     +        ' OPTION DE GENERATION            (IOPT) : ',I6/          #F
     +        ' OPTION DE NUMEROTATION DES S.D. (JOPT) : ',I6/          #F
     +        ' OPTION DE SUBDIVISION           (NOPT) : ',I6/)         #F
 5049 FORMAT(/' COORDONNEES INITIALES FOURNIES : X Y H DE I,J,K '/)     #F
 5100 FORMAT(2(1X,I3,I3,' : ',E11.4,1X,E11.4,4X))                       #F
 5101 FORMAT(1X,I3,I3,I3,' : ',E11.4,1X,E11.4,1X,E11.4,4X)              #F
 5201 FORMAT(' PAS SELON X   (X(1)) : ',E11.4)                          #F
 5202 FORMAT(' PAS SELON Y   (Y(1)) : ',E11.4)                          #F
 5203 FORMAT(' PAS SELON Z   (H(1)) : ',E11.4)                          #F
 5301 FORMAT(/' ABSCISSES DES POINTS  (X(*)) : '/(1X,6E11.4))           #F
 5302 FORMAT(/' ORDONNEES DES POINTS  (Y(*)) : '/(1X,6E11.4))           #F
 5303 FORMAT(/' COTES DES POINTS      (H(*)) : '/(1X,6E11.4))           #F
 5300 FORMAT(1X,20I3)                                                   #F
 5200 FORMAT(/' TABLEAU NUMAT DE TYPE ',I6,' :'/)                       #F
 5500 FORMAT(/' TYPE DES BANDES : '/)                                   #F
 5050 FORMAT(/' COORDONNEES INITIALES FOURNIES : X Y DE I,J '/)         #F
C
      END
