      SUBROUTINE SSPACD(M,IARAID,LARAID,NCODSA,MUA,IAAA,A,NCODSB,MUB,B,
     +                  VV4,NROOT,NC,NCI,N,NOSTRA,MANAG,INITX0,IFACTO,
     +                  TETATO,R,D,VEC,AR,BR,W,V,MUTA,ERVL,EIGV,VP,
     +                  NEXVEC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES VALEURS ET VECTEURS PROPRES EIGV ET VP DU PB :
C --   ( A - EIGV * B ) * VP = 0
C       PAR LA METHODE DE L ITERATION SIMULTANEE INVERSE
C           LA B-ORTHONORMALISATION
C           L ANALYSE DE RAYLEIGH-RITZ SUR L ESPACE ITERE
C       CF RAPPORT VALEURS PROPRES CLUB MODULEF JANVIER 1979
C       VERSION DOUBLE PRECISION ( APPELLE PAR SSPACE )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C -------------------
C IARAID: ADRESSE M DU TABLEAU DE LA MATRICE RAID NON FACTORISEE
C LARAID: LE NOMBRE DE MOTS DU TABLEAU RAID
C MUA,A,NCODSA ( B )   : POINTEUR , PROFIL ET STOCKAGE DE A ET B
C VV4   : VECTEUR(NCI,N) DES VECTEURS PROPRES DEJA CALCULES EN CAS DE
C         VALEURS PROPRES OUBLIEES . VP SINON .
C NROOT : NBRE DE VALEURS ET VECTEURS PROPRES A CALCULER
C NC    : MAJORATION DU NBRE DE VALEURS ET VECTEURS PROPRES A CALCULER
C NCI   : NBRE DE VALEURS ET VECTEURS PROPRES DEJA CALCULES
C N     : NBRE TOTAL DE D.L.
C NOSTRA: NBRE D ITERATIONS DEMANDEES . 0 => STRATEGIE AUTOMATIQUE
C MANAG : TABLEAU DESCRIPTIF DE CHAQUE ITERATION DEMANDEE
C INITX0: 0 X0 ESPACE DE DEPART DEJA DANS VP
C         1 X0 METHODE BATHE
C         2,3,4 X0 GENERE ALEATOIREMENT
C         5 DIAGNOSTIC ET ARRET
C IFACTO: 0 A N EST PAS FACTORISEE,1 SINON
C TETATO: FACTEUR DE TRANSLATION ( A => A - TETATO * B )
C R,D,VEC,G,AR,BR,W,V,MUTA,ERVL : TABLEAUX AUXILIAIRES
C
C PARAMETRES RESULTATS :
C ----------------------
C EIGV  : TABLEAUX DES NC VALEURS PROPRES CALCULEES
C VP    : TABLEAU DES NC VECTEURS PROPRES CALCULES  (NC,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS : BENAZETH-GOURDIN.SERVENIERE.PERRONNET LAN189 1976.9
C MODIFICATION : PERRONNET A. ANALYSE NUMERIQUE PARIS ET INRIA JUIN 1989
C MODIFICATION : AOUT 90
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C .....................................................................
      DOUBLE PRECISION U,T,RT,S
      DOUBLE PRECISION A(*),B(*),VP(NC,N),EIGV(NC),R(NC,N),D(NC),
     +                 VEC(NC,NC),AR(NC,NC),BR(NC,NC),W(N),V(N),ERVL(*),
     +                 VV4(*)
      DIMENSION M(*),MANAG(*),MUTA(NC),MUA(*),MUB(*)
      COMMON/ SECI00 /FAST,SCALE
 100  FORMAT(' APPROXIMATION DE X0        (INITX0) : ',I6)              #F
 110  FORMAT(' %% ERREUR SSPACD : 4 METHODES D''INITIALISATION X0',     #F
     +       ' EPUISEES ')                                              #F
 120  FORMAT(' NOMBRE D''ITERATIONS MAXIMUM (NITEM) : ',I6//            #F
     +    5('  MANAG(',I2,') : ',I1))                                   #F
 130  FORMAT(' ITERATION',I3,' SIMULTANEE SIMPLE')                      #F
 140  FORMAT(' ITERATION',I3,' M-ORTHONORMALISATION')                   #F
 150  FORMAT(' ITERATION',I3,' TEST SUR LES ANGLES ENTRE VECTEURS')     #F
 160  FORMAT(' ITERATION',I3,' TOUS LES ANGLES SUPERIEURS AU SEUIL')    #F
 170  FORMAT(' ITERATION',I3,' ANALYSE DE RAYLEIGHT-RITZ SUR L ESPACE IT#F
     +ERE')                                                             #F
 180  FORMAT(' ITERATION',I3,' CALCUL ABANDONNE . NOMBRE D''ITERATIONS' #F
     +      ,' INSUFFISANT . VVPR EST PERDUE'/)                         #F
 190  FORMAT(/' VALEURS PROPRES CALCULEES : '/1X,25('-')/               #F
     +     4(I4,' : ',G14.6))                                           #F
 200  FORMAT(' %% ERREUR SSPACD : RAIDEUR NON INVERSIBLE APRES ',       #F
     +       '10 ESSAIS'/)                                              #F
 210  FORMAT(' FIN SSPACD: ITERATION',I3,' CONVERGENCE REALISEE')       #F
C
C100  FORMAT(' APPROXIMATION OF X0        (INITX0) : ',I6)              #GB
C110  FORMAT(' %% ERROR SSPACD : 4 METHODS OF INITIALISATION OF X0',    #GB
C    +       ' SPENT ')                                                 #GB
C120  FORMAT(' MAXIMUM NUMBER OF ITERATIONS  (NITEM) : ',I6//           #GB
C    +    5('  MANAG(',I2,') : ',I1))                                   #GB
C130  FORMAT(' SIMULTANEOUS SIMPLE ITERATION',I3)                       #GB
C140  FORMAT(' ITERATION',I3,' M-ORTHONORMALISATION')                   #GB
C150  FORMAT(' ITERATION',I3,' TEST ON THE  ANGLES BETWEEN 2 VECTORS')  #GB
C160  FORMAT(' ITERATION',I3,' ALL ANGLES ARE GREATER THAN THE LIMIT')  #GB
C170  FORMAT(' ITERATION',I3,' ANALYSIS OF RAYLEIGHT-RITZ ON THE',      #GB
C    + 'ITERATIVE SPACE')                                               #GB
C180  FORMAT(' ITERATION',I3,' STOP  . NUMBER OF ITERATIONS'            #GB
C    +      ,' INSUFFICIENT . VVPR IS  LOST'/)                          #GB
C190  FORMAT(/' EIGEN VALUES COMPUTED : '/1X,25('-')/                   #GB
C    +     4(I4,' : ',G14.6))                                           #GB
C200  FORMAT(' %% ERROR SSPACD : STIFFNESS NON INVERSIBLE AFTER ',      #GB
C    +       '10 ATTEMPTS'/)                                            #GB
C210  FORMAT(' END SSPACD: ITERATION',I3,' CONVERGENCE ')               #GB
C
      IMPRIM=IINFO('I')
      IMPRE=IINFO('BAVARD')
C
C     --------------------------------------------------------
C     INITIALISATIONS DES SEUILS DE PRECISION OU CONVERGENCE
C     RTOL EST LA TOLERANCE DE CONVERGENCE DES VALEURS PROPRES
C     --------------------------------------------------------
      MEMEPR = 1
      IF (NCODSA.NE.NCODSB) THEN
         MEMEPR = 0
      ELSE
         DO 30 I=N+1,1,-1
            IF (MUA(I).NE.MUB(I)) GO TO 111
 30      CONTINUE
         GOTO 112
 111     MEMEPR = 0
 112     CONTINUE
      END IF
      NIVEAU = 3
      EPS    = 1.E-06
      FAST   = 5.E-05
      SCALE  = SQRT(RINFO('GRAND'))
      RTOL   = 5.E-04
      TRANSL = 1.E-4
      ALPHA  = 0.5
      IPASS  = 0
C
C     ***********
C     * ETAPE 1 *  CALCUL DU SOUS ESPACE X0 DE DEPART (NC VECTEURS)
C     ***********
C     SI ON A UNE APPROXIMATION DES NC PREMIERS V.P. ONT L'UTILISE
C     DIRECTEMENT (INITX0=0)
C
      IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,100) INITX0
      J = INITX0+1
      IF (J.EQ.2) THEN
C
C        INITX0=1 : METHODE BATHE
C        ------------------------
C        CALCUL DES QUOTIENTS DE RAYLEIGH V(I)=ABS( A(I,I) /B(I,I) )
C        INITIALISATION DE LA PREMIERE COLONNE DE VP AVEC B(I,I)
C
         IF (NCODSB.NE.0) THEN
C
C           ------  A ET B ONT MEME PROFIL NON DIAGONAL
C
            DO 1 J=1,N
               MUJ     = MUA(J+1)
               V(J)    = ABS(B(MUJ)/A(MUJ))
               VP(1,J) = B(MUJ)
 1          CONTINUE
         ELSE
C
C           ------  A EST NON DIAGONALE B EST DIAGONALE
C
            DO 2 J=1,N
               MUJ     = MUA(J+1)
               V(J)    = ABS(B(J)/A(MUJ))
               VP(1,J) = B(J)
 2          CONTINUE
         ENDIF
C
C        INITIALISATION A 0 DES AUTRES COLONNES
C
         DO 3 J=2,NC
            DO 3 I=1,N
               VP(J,I) = 0.
 3       CONTINUE
C
C        ON CHOISIT PARMI LES VECTEURS DE BASE CEUX QUI ONT LES MEILLEUR
C        QUOTIENTS DE RAILEIGH
C
         DO 5 J=2,NC
            RT = 0.
            DO 4 I=1,N
               IF (V(I).GE.RT) THEN
                  RT = V(I)
                  IJ = I
               ENDIF
 4          CONTINUE
            V(IJ)    = 0.
            VP(J,IJ) = 1.
 5       CONTINUE
      ELSE IF (J.EQ.3) THEN
C
C        INITX0=2 : GENERATION ALEATOIRE DU SOUS ESPACE X0
C        -------------------------------------------------
C
         CALL ALEAD(3,N*NC,VP)
      ELSE IF (J.EQ.4) THEN
C
C        INITX0=3 : GENERATION ALEATOIRE DU SOUS ESPACE X0
C        -------------------------------------------------
C
         CALL ALEAD(7,N*NC,VP)
      ELSE IF (J.EQ.5) THEN
C
C        INITX0=4 : GENERATION ALEATOIRE DU SOUS ESPACE X0
C        -------------------------------------------------
C
         CALL ALEAD(11,N*NC,VP)
      ELSE IF (J.EQ.6) THEN
C
C        INITX0=5 : ARRET DU TRAITEMENT
C        ------------------------------
C
         WRITE (IMPRIM,110)
         STOP
      ENDIF
C
C     ***********
C     * ETAPE 2 *  ITERATIONS DE SOUS ESPACE
C     ***********
C     DEBUT DU TRAITEMENT.VP CONTIENT LES VECTEURS DE DEPART.
C     -------------------------------------------------------
C
C     ON PREPARE LE CYCLE DES ITERATIONS . R = B(VP)
C     ----------------------------------------------
C
      CALL APBEBD(NCODSB,MUB,B,VP,NC,N,R)
C
C     FACTORISATION DE A EN L*D*TL
C
      IF (IFACTO.EQ.0) THEN
 1000    CALL TRTATA(M(IARAID),M(IAAA),LARAID)
         CALL MUA2PD(N,MEMEPR,1.D00,NCODSA,MUA,A,-DBLE(TETATO),NCODSB,
     +               MUB,B,MUA,A)
         CALL CRMC1D(MUA,A,N,EPS,0,IABS(IMPRE),A,NRETOU)
         IF (NRETOU.NE.0) THEN
            IPASS = IPASS + 1
            IF (IPASS.EQ.10) THEN
               WRITE (IMPRIM,200)
               STOP
            ENDIF
            TETATO = TETATO*(1.+TRANSL)
            IF (TETATO.EQ.0.) TETATO = 1.
            GOTO 1000
         ENDIF
      ENDIF
C
C     INITIALISATION
C     --------------
C
      DO 6 I=1,NC
         D(I)    = 0.
         EIGV(I) = 0.
 6    CONTINUE
      NITEM = NOSTRA
      IF (NOSTRA.LE.0) THEN
C
C        STRATEGIE AUTOMATIQUE
C        ---------------------
C
         NITEM    = 25
         MANAG(1) = 1
         MANAG(2) = 3
         MANAG(3) = 1
         MANAG(4) = 1
         MANAG(5) = 4
         MANAG(6) = 1
         MANAG(7) = 1
         MANAG(8) = 3
         DO 7 I=9,NITEM
            MANAG(I) = 5
 7       CONTINUE
         GOTO 1010
      ENDIF
C
C     STRATEGIE DE L UTILISATEUR
C     --------------------------
C
      DO 8 I=1,NITEM
         IF (MANAG(I).LE.0 .OR. MANAG(I).GT.5) MANAG(I)=5
 8    CONTINUE
      MANAG(NITEM) = 5
 1010 IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,120) NITEM,(I,MANAG(I),I=1,
     +    NITEM)
      K = 0
C
C     STRATEGIE DIRIGEE PAR MANAG
C     ---------------------------
C
 1020 K = K+1
      IF (MANAG(K).LT.5) THEN
C
C        +++++++++++++++++++++++++++++
C        1:ITERATION SIMULTANEE SIMPLE
C        +++++++++++++++++++++++++++++
C
         IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,130) K
C
C        ON ECRASE VP PAR R=B*VP=B*XK . ON CALCULE XK+1=VP TQ
C        L*D*TL*XK+1=A*XK+1=B*XK
C
         CALL DRCR1D(MUA,A,R,N,NC,NIVEAU,VP)
C
 1030    IF (MANAG(K).NE.1 .AND. MANAG(K).NE.4) THEN
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     2:ITERATION SIMULTANEE AVEC B ORTHONORMALISATION+VALEURS PROPRES
C     3:IDEM MAIS SANS CALCUL DES VALEURS PROPRES
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
            IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,140) K
C
C           ON REMPLACE R PAR R= VP BORTHONORME
C           R = XK+1/NORME(XK+1)
C
            CALL ORTHOD(N,MUB,B,NCODSB,VV4,NCI,VP,NC,V,W, EIGV,R)
            IF (MANAG(K).EQ.3) THEN
C
C              SI MANAG(K)=3 SAUT DU CALCUL DES VALEURS PROPRES
C
               CALL TRTATA(R,VP,2*NC*N)
               GOTO 1040
            ENDIF
C
C           CALCUL DES VALEURS PROPRES A PARTIR DU QUOTIENT DE RAYLEIGHT
C           EIGV  = ( TR * A * R ) / (TR * B * R )
C                 = ( TR * L * D * TL * R ) = ( D * TL * R , TL * R)
C           CALCUL DE TL * R
C
            DO 9 J=1,N
               DO 9 I=1,NC
                  VP(I,J) = 0.
 9          CONTINUE
            IA = 0
            I1 = N+1
            DO 11 J=2,I1
               I2 = J-1
               I  = J-MUA(J)+MUA(I2)
               IJ = I2-1
               IF (IJ.GE.I) THEN
                  DO 10 I3=I,IJ
                     IA = IA+1
                     S  = A(IA)
                     DO 10 IL=1,NC
                        VP(IL,I3) = VP(IL,I3) + S * R(IL,I2)
 10               CONTINUE
               ENDIF
C
C              LE COEFFICIENT DIAGONAL DE TL=1.
C
               IA = IA+1
               DO 11 IL=1,NC
                  VP(IL,I2) = VP(IL,I2) + R(IL,I2)
 11            CONTINUE
C
C           CALCUL DE ( D * TL * R , TL * R )
C
            DO 13 J=1,NC
               S = 0.
               DO 12 I=1,N
                  S = S + A(MUA(I+1)) * VP(J,I) ** 2
 12            CONTINUE
               EIGV(J) = S
 13         CONTINUE
C
C           REORDONNANCEMENT DES VALEURS ET VECTEURS PROPRES DE R DANS V
C           ------------------------------------------------------------
C
            CALL ORDRED(EIGV,MUTA,NC)
            IF (NEXVEC.EQ.1) THEN
               DO 14 I=1,NC
                  IL = MUTA(I)
                  DO 14 J=1,N
                     VP(I,J) = R(IL,J)
 14            CONTINUE
            ENDIF
C
C           D CONTIENT LES VALEURS PROPRES DE L ITERATION PRECEDENTE
C           ---------------------------------------------------------
            DO 15 I=1,NC
               D(I) = EIGV(I)
 15         CONTINUE
         ENDIF
C
C        ON PREPARE L'ETAPE SUIVANTE : R = B * VP
C        ----------------------------------------
C
 1040    CALL APBEBD(NCODSB,MUB,B,VP,NC,N,R)
         IF (MANAG(K).NE.4) GOTO 1060
C
C        +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        4: TEST SUR LES ANGLES (VP(1),VP(I))>ALPHA PAS DE B-ORTHONORMAL
C        +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        CALCUL DE  V1T*B(V1)=T
C
         IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,150) K
         T = 0.
         DO 16 I=1,N
            T = T+ VP(1,I)* R(1,I)
 16      CONTINUE
         DO 18 I=2,NC
C           CALCUL DE ANGLE= 1-ABS(V1T*B(VI) /RACINE((VIT*B(VI))*T))
            S = 0.
            U = 0.
            DO 17 J=1,N
               S = S + VP(1,J) * R(I,J)
               U = U + VP(I,J) * R(I,J)
 17         CONTINUE
            U     = SQRT(U) * SQRT(T)
            ANGLE = 1 - ABS(S/U)
            IF (ANGLE.LT.ALPHA) THEN
               MANAG(K) = 3
               GOTO 1030
            ENDIF
 18      CONTINUE
         IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,160) K
         GOTO 1060
      ENDIF
C
C     +++++++++++++++++++++++++++++++++++++++++++++
C     5:ANALYSE DE RAYLEIGH-RITZ SUR L ESPACE ITERE
C     +++++++++++++++++++++++++++++++++++++++++++++
C
      IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,170) K
C
C     CALCUL DES OPERATEURS PROJETES :AR=VPT*A(VP) ;BR=VPT*B(VP)
C     D'ABORD  A PARTIR DE R ON TROUVE VP TEL QUE A(VP)=R
C     C.A.D:A(XK+1BARRE)= YK=BXK=R ET ON AURA:VP=XK+1BARRE
C     ----------------------------------------------------------
C
      CALL DRCR1D(MUA,A,R,N,NC,NIVEAU,VP)
C
C     MAINTENANT AR=VPT*R=(XK+1BARRE)T*A(XK+1BARRE)
C
      DO 20 I=1,NC
         DO 20 J=1,I
            S = 0.
            DO 19 L=1,N
               S = S + R(J,L) * VP(I,L)
 19         CONTINUE
            AR(J,I) = S
            AR(I,J) = S
 20      CONTINUE
C
C     ON REMPLACE R PAR R=B(VP)=B(XK+1)
C
      CALL APBEBD(NCODSB,MUB,B,VP,NC,N,R)
C
C     MAINTENANT BR=VPT*R=(XK+1BARRE)T*B(XK+1BARRE)
C
      DO 22 I=1,NC
         DO 22 J=1,I
            S = 0.
            DO 21 L=1,N
               S = S+R(J,L)*VP(I,L)
 21         CONTINUE
            BR(I,J) = S
            BR(J,I) = S
 22   CONTINUE
C
C     RESOLUTION DU PROBLEME PROJETE AR(X)=L*BR(X)
C     VEC=QK+1 EST FORME DES NC VECTEURS PROPRES X
C     ---------------------------------------------
C
      IMPRS = IMPRE
C      IMPRE = MAX( ABS(IMPRE)-5,0)    OPTIM
      CALL JACOBD(AR,BR,VEC,EIGV,NC,RTOL,ERVL)
      IMPRE = IMPRS
C
C     REORDONNANCEMENT DES VALEURS ET VECTEURS PROPRES SUIVANT LEUR
C     MODULE CROISSANT
C
      CALL ORDRED(EIGV,MUTA,NC)
      IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,190) (I,EIGV(I)+TETATO,I=1,NC)
C
C     POUR ECONOMISER UN PEU ON ECRIT VECT REORDONNEE DANS AR
C
      DO 23 I=1,NC
         IMA = MUTA(I)
         DO 23 J=1,NC
            AR(J,I) = VEC(J,IMA)
 23   CONTINUE
C
C     CALCULONS LES VECTEURS PROPRES: XK=(XK+1BARRE)*QK+1
C     C.A.D: R=VP*AR
C
      DO 25 I=1,N
         DO 25 J=1,NC
            S = 0.
            DO 24 L=1,NC
               S = S+VP(L,I)*AR(L,J)
 24         CONTINUE
            R(J,I) = S
 25   CONTINUE
      CALL ORTHOD(N,MUB,B,NCODSB,VV4,NCI,R,NC,V,W, EIGV,VP)
C
C     TEST DE CONVERGENCE
C     -------------------
C
      DO 26 I=1,NROOT
         S = ABS(EIGV(I))
         T = ABS(EIGV(I)-D(I))
         IF (T.GT.RTOL*S) GOTO 1050
 26   CONTINUE
      GOTO 1070
C
C     ON PREPARE L ETAPE SUIVANTE
C     ---------------------------
C
 1050 DO 27 I=1,NC
         D(I) = EIGV(I)
 27   CONTINUE
C
C     ON CALCULE  YK+1=B(XK+1) C.A.D:  R=B(VP).
C
      CALL APBEBD(NCODSB,MUB,B,VP,NC,N,R)
C
C     LIMITATION DES ITERATIONS
C     -------------------------
C
 1060 IF (K.LT.NITEM) GOTO 1020
      WRITE (IMPRIM,180) NITEM
      STOP
C
C     TRANSPOSITION DU TABLEAU DES VECTEURS PROPRES
C     ---------------------------------------------
C
 1070 IF (NEXVEC.EQ.1) THEN
         LAUX  = NC * N * 2
         CALL ATAD(NC,N,VP,R)
         CALL TRTATA(R,VP,LAUX)
      ENDIF
C
C     REORDONNANCEMENT DES VALEURS ET VECTEURS PROPRE ET TRANSLATION
C     --------------------------------------------------------------
C
      CALL REORDD(EIGV,VP,NC,N,1,-TETATO)
C
C     IMPRESSIONS DIVERSES
C     --------------------
C
      IF (IABS(IMPRE).GE.5) THEN
         WRITE (IMPRIM,210) K
         WRITE (IMPRIM,190) (I,EIGV(I),I=1,NC)
      ENDIF
      END
