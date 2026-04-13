      SUBROUTINE LANCZR(M,A,B,HOUS,Y,X0,X1,V,W,ALFA,BETA,EIGV,NTDL,MUA,
     +                  MUB,LNOBL,TETA,NITER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CE SOUS-PROGRAMME EFFECTUE LE CALCUL DES VALEURS PROPRES DANS
C  ---   LE CAS REEL SIMPLE PRECISION ( APPELE PAR LANCZO )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C M       : SUPER TABLEAU DE TRAVAIL
C A,MUA,B,MUB : LES DEUX MATRICES DU PROBLEME ET LEUR POINTEUR
C HOUS    : TABLEAU CONTENANT LES COMPOSANTES NON NECESSAIREMENT NULLES
C         : SERVANT AU CALCUL DES MATRICES ELEMENTAIRES DE HOUSEHOLDER
C Y,X0,X1,V,W : TABLEAUX DE TRAVAIL(DIM NTDL,SAUF W: 2*NTDL)
C ALFA    : TABLEAU CONTENANT EN SORTIE LA DIAGONALE DE LA MATRICE
C         : L-1*B*L-T TRIDIAGONALISEE
C BETA    :                             LA SOUS-DIAGONALE
C EIGV    : LES VALEURS PROPRES CALCULEES
C LNOBL   : NBRE DE D.L. A BLOQUER A ZERO
C TETA    : TRANSLATION DE TETA*B DE A
C NITER   : NBRE D ITERATIONS A EFFECTUER OU ORDRE DE LA MATRICE
C           TRIDIAGONALE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : J.GALLEGO A.PERRONNET  LAN 189 PARIS 1978 1979
C  MODIFICATION : AOUT 90
C  ...................................................................
      INTEGER P,P1,PNK1
      DOUBLE PRECISION Z,Z1
      DIMENSION M(*),A(*),B(*),HOUS(*),Y(*),X0(*),X1(*),V(*),
     +          ALFA(*),BETA(*),MUA(*),MUB(*),EIGV(*),W(*)
 100  FORMAT(' %% ERREUR LANCZR : RIGIDITE NON INVERSIBLE'/)
 110  FORMAT(' VALEURS PROPRES :'/1X,17('-')/4(I6,' : ',G12.4))
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
C     INITIALISATION DES SEUILS ET DES VECTEURS AUXILIAIRES
C     -----------------------------------------------------
C
      EPS     = 1.E-04
      NENTRE  = 1
      BETA(1) = 0
      Y(1)    = 1.
      X1(1)   = 0.
      DO 1 I=2,NTDL
         Y(I)  = 0.
         X1(I) = 0.
 1    CONTINUE
C      NCODSA = 0     OPTIM
C       IF (MUA(2).EQ.1) NCODSA = 1     OPTIM
      NCODSB = 0
      IF (MUB(2).EQ.1) NCODSB = 1
C
C     FACTORISATION DE LA MATRICE A
C     -----------------------------
C
      CALL CHMC1R(MUA,A,NTDL,EPS,NENTRE,IABS(IMPRE),A,J)
      IF (J.NE.0) THEN
         WRITE (IMPRIM,100)
         STOP
      ENDIF
C
C     LES ITERATIONS SUR LA TRIDIAGONALISATION DE LA MATRICE
C     ------------------------------------------------------
C
      DO 2 K=1,NITER
         DO 3 J=1,NTDL
            X0(J) = X1(J)
            X1(J) = Y(J)
 3       CONTINUE
C
C        ------  ON MULTIPLIE PAR L-1 * B * L-T  ------
C              PREMIERE ETAPE ON RESOUD LT * V = Y
C
         CALL DRCH1R(MUA,A,Y,NTDL,1,0,Y)
C
C        ------  ON MULTIPLIE LE RESULTAT PAR B  ------
C
         CALL APBEBR(NCODSB,MUB,B,Y,1,NTDL,V)
C
C        ------  ON RESOUT LT * V = V  ------
C
         CALL DRCH1R(MUA,A,V,NTDL,1,1,V)
C
C        CALCUL DE ALFA(K) ET BETA(K)
C        ----------------------------
C
         Z = SDOT(NTDL,X1,1,V,1)
         ALFA(K) = Z
         DO 4 J=1,NTDL
            Y(J) = V(J) - Z * X1(J)
 4       CONTINUE
C
C        SI K=1 ON SAUTE LE CALCUL DE BETA
C
         IF (K.EQ.1) THEN
C
C           NORMALISATION DU VECTEUR Y
C 
            VAL = SDOT(NTDL,Y,1,Y,1)
            VAL = 1.D+00 / SQRT(VAL)
            CALL SSCAL(NTDL,VAL,Y,1)  

            GO TO 9  
         ENDIF

         Z = SDOT(NTDL,X0,1,V,1)
         BETA(K) = Z
C
C        SI K=NTDL ON NE CALCULE PAS Y
C
         IF (K.EQ.NTDL) GOTO 2
         DO 5 J=1,NTDL
            Y(J) = Y(J) - Z * X0(J)
 5       CONTINUE
C
C        NORMALISATION DU VECTEUR Y
C 
         VAL = SDOT(NTDL,Y,1,Y,1)
         VAL = 1.D+00 / SQRT(VAL)
         CALL SSCAL(NTDL,VAL,Y,1)  
C
C        NORMALISATION ET REORTHOGONALISATION DE Y PAR RAPPORT AUX
C        VECTEURS DEJA CALCULES
C        CALCUL DE ZK+1=PK-1*PK-2* ... *P1*YK+1
C
         DO 6 I=2,K
            Z = 0.D0
            P = ( 2 * NTDL * (I-1) + I * (3-I) ) / 2
C
C           P EST L INDICE DANS HOUS DE LA 1-ERE COMPOSANTE NON NULLE DU
C           IEME VECTEUR
C
            NIP = NTDL - I + P
            DO 7 J=P,NIP
C
C           NTDL-I+P EST L INDICE DE LA DERNIERE COMP DU I EME VECTEUR
C
               L = J - P + I
C              L VARIE DE I A NTDL
               Z = Z + HOUS(J) * Y(L)
 7          CONTINUE
            Z = Z / HOUS(I)
            DO 8 J=I,NTDL
               JJ = P + J - I
               Y(J) = Y(J) - Z * HOUS(JJ)
 8          CONTINUE
 6       CONTINUE
C
C        CALCUL DU K+1 IEME VECTEUR DE HOUSEHOLDER ET DE LA
C        CONSTANTE CORRESPONDANTE
C
 9       Z = 0.D0
         K1 = K + 1
         DO 10 I=K1,NTDL
            Z = Z + Y(I) * Y(I)
 10      CONTINUE
         P = ( 2 * ( K * NTDL + 1 ) - K * (K-1) ) / 2
         PNK1 = P + NTDL - K - 1
         IF (Z.LE.10D-16) GOTO 14
         Z1 = Y(K+1)
         Z  = DSIGN(DSQRT(Z),Z1)
C
C        P EST L INDICE DE LA PREMIERE COMPOSANTE NON NULLE
C        DU K+1 IEME VECTEUR
C
         HOUS(P)   = Y(K+1) + Z
         HOUS(K+1) = HOUS(P) * Z
         IF (K.EQ.NTDL-1)  GOTO 13
         P1 = P + 1
         DO 12 J=P1,PNK1
C
C           LE K+1 IEME VECTEUR A NTDL-K COMPOSANTES NON NULLES
C           LA DERNIERE COMPOSANTE DU K+1 IEME VECTEUR A POUR INDICE
C           P+NTDL-K-1
C
            L = J - P + K + 1
            HOUS(J) = Y(L)
 12      CONTINUE
         GOTO 13
C
C        SI NORME DE Z EST NULLE,LE K+1 IEME VECTEUR EST NUL ET
C        LA CONSTANTE CORRESPONDANTE VAUT 1
C
 14      HOUS(K+1) = 1
         DO 15 J=P,PNK1
            HOUS(J) = 0
 15      CONTINUE
 13      CONTINUE
C
C        CALCUL DE XK+1 QUI EST DANS Y
C        XK+1=P1*P2* ... *PK*PK+1*EK+1
C
         DO 16 J=1,NTDL
            Y(J) = 0
 16      CONTINUE
         Y(K+1) = 1
         K1 = K + 1
         DO 17 I=2,K1
            Z = 0.D0
            L = K + 3 - I
            P = ( 2 * NTDL * (L-1) + L * (3-L) ) / 2
C
C           P EST L INDICE DU PREMIER ELEMENT DU L IEME VECT DE HOUS
C           L VARIE DE K+1  A 2
C
            NLP = NTDL - L + P
            DO 18 J=P,NLP
               MM = J - P + L
               Z  = Z + HOUS(J) * Y(MM)
 18         CONTINUE
            Z = Z / HOUS(L)
            DO 19 J= L,NTDL
               JJ   = P + J - L
               Y(J) = Y(J) - Z * HOUS(JJ)
 19         CONTINUE
 17      CONTINUE
 2    CONTINUE
C
C     CALCUL DES VALEURS PROPRES SUR LA MATRICE TRIDIAGONALE
C     ------------------------------------------------------
C
      CALL EA09CR(ALFA,BETA,EIGV,NITER,X0)
C
C     INVERSION DES VALEURS PROPRES
C     -----------------------------
C
      DO 20 I=1,NITER
         EIGV(I) = 1./EIGV(I)
 20   CONTINUE
C
C     CLASSEMENT DES VALEURS PROPRES DANS L ORDRE CROISSANT
C     ------------------------------ ET TRANSLATION  ------
C
      CALL REORDR(EIGV,EIGV,NITER,1,0,TETA)
C
C     RECHERCHE DES VALEURS PROPRES ASSOCIEES AUX D.L. BLOQUES
C     --------------------------------------------------------
C
      IF ((IABS(IMPRE).GE.4) .AND. (IABS(IMPRE).LE.9)) THEN
         WRITE (IMPRIM,110) (I,EIGV(I),I=1,(NITER-4)/2)
      ELSE IF (IABS(IMPRE).EQ.10) THEN
         WRITE (IMPRIM,110) (I,EIGV(I),I=1,NITER)
      ENDIF
      END
