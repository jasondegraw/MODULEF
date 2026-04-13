      SUBROUTINE LANCZD(M,A,B,HOUS,Y,X0,X1,V,W,ALFA,BETA,EIGV,NTDL,MUA,
     +                  MUB,LNOBL,TETA,NITER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CE SOUS-PROGRAMME EFFECTUE LE CALCUL DES VALEURS PROPRES DANS
C  ---   LE CAS REEL DOUBLE PRECISION ( APPELE PAR LANCZO )
C        ( VOIR COMMENTAIRES LANCZR : BIBLIOTHEQUE RESR )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  MODIFICATION AOUT 90
C  ...................................................................
      INTEGER P,P1,PNK1
      DOUBLE PRECISION Z,Z1,DDOT
      DOUBLE PRECISION A(*),B(*),HOUS(*),Y(*),X0(*),X1(*),V(*),
     +                 ALFA(*),BETA(*),EIGV(*),W(*)
      DOUBLE PRECISION DVAL
      DIMENSION M(*),MUA(*),MUB(*)
 100  FORMAT(' %% ERREUR LANCZD : RIGIDITE NON INVERSIBLE'/)
 110  FORMAT(' VALEURS PROPRES :'/1X,17('-')/4(I6,' : ',G12.4))
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
C     INITIALISATION DES SEUILS ET DES VECTEURS AUXILIAIRES
C     -----------------------------------------------------
C
      EPS    = 1.E-12
      NENTRE = 1
      BETA(1)= 0.D00
      Y(1)   = 1.D00
      X1(1)  = 0.D00
      DO 1 I=2,NTDL
         Y(I)  = 0.D00
         X1(I) = 0.D00
 1    CONTINUE
C      NCODSA = 0    OPTIM
C      IF (MUA(2).EQ.1) NCODSA = 1    OPTIM
      NCODSB = 0
      IF (MUB(2).EQ.1) NCODSB = 1
C
C     FACTORISATION DE LA MATRICE A
C     -----------------------------
C
      CALL CHMC1D(MUA,A,NTDL,EPS,NENTRE,IABS(IMPRE),A,J)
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
         CALL DRCH1D(MUA,A,Y,NTDL,1,0,Y)
C
C        ------  ON MULTIPLIE LE RESULTAT PAR B  ------
C
         CALL APBEBD(NCODSB,MUB,B,Y,1,NTDL,V)
C
C        ------  ON RESOUT LT * V = V  ------
C
         CALL DRCH1D(MUA,A,V,NTDL,1,1,V)
C
C        CALCUL DE ALFA(K) ET BETA(K)
C        ----------------------------
C
         Z = DDOT(NTDL,X1,1,V,1)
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
            DVAL = DDOT(NTDL,Y,1,Y,1)
            DVAL = 1.D+00 / DSQRT(DVAL)
            CALL DSCAL(NTDL,DVAL,Y,1)  

            GO TO 11  
         ENDIF

         Z = DDOT(NTDL,X0,1,V,1)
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
         DVAL = DDOT(NTDL,Y,1,Y,1)
         DVAL = 1.D+00 / DSQRT(DVAL)
         CALL DSCAL(NTDL,DVAL,Y,1)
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
C              NTDL-I+P EST L INDICE DE LA DERNIERE COMP DU I EME VECTEU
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
C     CALCUL DU K+1 IEME VECTEUR DE HOUSEHOLDER ET DE LA
C     CONSTANTE CORRESPONDANTE
C
 11      Z = 0.D0
         K1 = K + 1
         DO 12 I=K1,NTDL
            Z = Z + Y(I) * Y(I)
 12      CONTINUE
         P = ( 2 * ( K * NTDL + 1 ) - K * (K-1) ) / 2
         PNK1 = P + NTDL - K - 1
         IF (Z.LE.10D-16) GOTO 13
         Z1 = Y(K+1)
         Z  = DSIGN(SQRT(Z),Z1)
C
C     P EST L INDICE DE LA PREMIERE COMPOSANTE NON NULLE
C     DU K+1 IEME VECTEUR
C
         HOUS(P)   = Y(K+1) + Z
         HOUS(K+1) = HOUS(P) * Z
         IF (K.EQ.NTDL-1) GOTO 15
         P1 = P + 1
         DO 14 J=P1,PNK1
C
C           LE K+1 IEME VECTEUR A NTDL-K COMPOSANTES NON NULLES
C           LA DERNIERE COMPOSANTE DU K+1 IEME VECTEUR A POUR INDICE
C           P+NTDL-K-1
C
            L = J - P + K + 1
            HOUS(J) = Y(L)
 14      CONTINUE
         GOTO 15
C
C        SI NORME DE Z EST NULLE,LE K+1 IEME VECTEUR EST NUL ET
C        LA CONSTANTE CORRESPONDANTE VAUT 1
C
 13      HOUS(K+1) = 1.D00
         DO 16 J=P,PNK1
            HOUS(J) = 0.D00
 16      CONTINUE
 15      CONTINUE
C
C        CALCUL DE XK+1 QUI EST DANS Y
C        XK+1=P1*P2* ... *PK*PK+1*EK+1
C
         DO 17 J=1,NTDL
            Y(J) = 0.D00
 17      CONTINUE
         Y(K+1) = 1
         K1 = K + 1
         DO 18 I=2,K1
            Z = 0.D0
            L = K + 3 - I
            P = ( 2 * NTDL * (L-1) + L * (3-L) ) / 2
C
C           P EST L INDICE DU PREMIER ELEMENT DU L IEME VECT DE HOUS
C           L VARIE DE K+1  A 2
C
            NLP = NTDL - L + P
            DO 19 J=P,NLP
               MM = J - P + L
               Z  = Z + HOUS(J) * Y(MM)
 19         CONTINUE
            Z = Z / HOUS(L)
            DO 20 J= L,NTDL
               JJ   = P + J - L
               Y(J) = Y(J) - Z * HOUS(JJ)
 20         CONTINUE
 18      CONTINUE
 2    CONTINUE
C
C     CALCUL DES VALEURS PROPRES SUR LA MATRICE TRIDIAGONALE
C     ------------------------------------------------------
C
      CALL EA09CD(ALFA,BETA,EIGV,NITER,X0)
C
C     INVERSION DES VALEURS PROPRES
C
      DO 21 I=1,NITER
         EIGV(I) = 1./EIGV(I)
 21   CONTINUE
C
C     CLASSEMENT DES VALEURS PROPRES DANS L ORDRE CROISSANT
C     -------------------------------- ET TRANSLATION  ----
C
      CALL REORDD(EIGV,EIGV,NITER,1,0,TETA)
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
