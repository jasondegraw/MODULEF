      SUBROUTINE ELECUT(IPE,GEO3,GEO4,LLSARC,CUTLST,NPROB
     +                  ,COORP,NPO,SOLU)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RENVOYER L'INTERSECTION D'UN ELEMENT AVEC LE PLAN DE COUPE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      IPE = POINTEUR SUR L'ELEMENT
C      GEO3,GEO4
C      LLSARC(I) : = 0 SI L'ARETE I N'EST PAS COUPE
C                  = NUMERO DU DEUXIEME INDICE DE CUTLST OU
C                    L'INTERSECTION AVEC L'ARETE I EST STOCKEE
C
C      CUTLST( 1:3 , I ) : COORDONNEES DE L'INTERSECTION DU PLAN DE
C                          COUPE AVEC L'ARETE
C      CUTLST( 4 , I )   : SOLUTION AU POINT D'INTERSECTION (NPROB = 4)
C
C      NPROB = 3 --> SEUL CALCUL DE LA GEOMETRIE
C            = 4 --> GEOMETRIE + SOLUTION AUX INTERSECTION D'ARETES
C                   ( NPROB = 4 JAMAIS TESTE A CE JOUR ! )
C
C SORTIE :
C     COORP(1:3,1:NPO) = COORDONNEES DE L'INTERSECTION DE L'ELEMENT
C                        AVEC LE PLAN.
C                        CETTE INTERSECTION DOIT ETRE UNE SURFACE
C                        COORP CONTIENT LES COORDONNEES DES POINTS
C                        DEFINISSANT LA SURFACE RANGEES SUIVANT LES
C                        CONVENTION DE MODULEF ( CF NOPO BROCHURE [2] )
C     NPO : NOMBRE DE POINT D'INTERSECTION
C           CA PEUT ETRE EGAL A 3,4,6 OU 8
C           SI PAR EXEMPLE IL Y A 5 POINTS D'INTERSECTION CE NOMBRE
C           EST RAMENE A 6 PAR INTERPOLATION D'UN POINT SUR LE
C           DERNIER SEGMENT ( PAREIL POUR 7 --> 8 )
C     SOLU(1:NPO) : TABLEAU DES SOLUTIONS AUX POINTS PRECEDANTS
C                   ( VALABLE SI NPROB = 4 !! A TESTER !! )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA- MAI 1988
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      INTEGER GEO3(*),GEO4(*),LLSARC(*),NUAR(20),NONO(10)
      REAL CUTLST(NPROB,*),COORP(3,*),SOLU(*)
C
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
C
C === INITIALISATION
      DATA NONO/1,2,3,4,5,6,7,8,9,10/
C
C     --- ON SE TROUVE SUR L'ELEMENT I
      NBFE = GEO3(IPE)
      NPI = 0
      NECHEC = 0
C
C     ==== ETAPE 1 ====  INTERSECTION ====
C     --- EXPLORATION DES FACES DE L'ELEMENT I
      DO 2  J = 1 , NBFE
         IPF = ABS(GEO3(J+IPE)) + 1
         NBRAR = ABS(GEO4(IPF))
         NPL = 0
C        --- EXPOLRATION DES ARETES DE FACE J DE L'ELEMENT I
         DO 3 K = 1 , NBRAR
            IPA = IPF+K
            NUAGLO = ABS( GEO4( IPA ) )
            IF ( LLSARC(NUAGLO) .EQ. 0 )  GOTO 3
            NPI = NPI + 1
            NPL = NPL + 1
            NUAR(NPI) = LLSARC(NUAGLO)
3        CONTINUE
C        --- PRECAUTION POUR LES ARETES COUPEES PRES DE LEURS EXTREMITE
C            : UN MEME POINT RISQUE D'APPARTENIR A DEUX ARETES
C              DIFFERENTES DE LA MEME FACETTE ; IL FAUT ALORS EN
C               ELIMINER UN
19       CONTINUE
         DO 16 K = NPI-NPL+1 , NPI
            IF ( NUAR(K) .LT. 0 ) THEN
C              --- ARETE COUPEE A SON EXTREMITE
               DO 17 L = K+1 , NPI
                  IF ( NUAR(L) .LT . 0 ) THEN
C                    --- EN VOICI UNE AUTRE COUPEE A SON EXTREMITE
                     IF ( NUAR(K) .EQ. NUAR(L) )THEN
C                       --- C'EST LE MEME POINT
C                       --- ON DETRUIT LE DEUXIEME
                        DO 18 M = L+1 , NPI
                           NUAR(M-1) = NUAR(M)
18                      CONTINUE
                        NPI = NPI - 1
                        NPL = NPL - 1
                        GOTO 19
                     ENDIF
                  ENDIF
17             CONTINUE
            ENDIF
16       CONTINUE
C        --- SI LA FACETTE N'A QU'UN POINT DE CONTACT AVEC LE PLAN
C               DE COUPE ON N'EN TIENDRA PAS COMPTE :
         IF ( NPL .EQ. 1 ) NPI = NPI - 1
C         --- SI LE NOMBRE DE POINTS DE CONTACTE EST  >2  IL FAUT
C             DEFINIR DES POINTS INTERMEDIAIRES POUR LA RAISON
C             SUIVANTE :
C             POUR DEFINIR LES ARETES ( UN PEU PLUS LOIN ) ON PRENDRA
C             DANS LE TABLEAU NUAR() DEUX ELEMENTS SUCCESSIF D'INDICE
C             IMPAIRE-PAIRE ( DANS CET ORDRE )
C               SI IL Y A UNIQUEMENT DEUX POINTS ILS DEFINISENT UNE
C             ARETE . SI IL Y A PLUS DE 2 POINT IL'Y A DONC PLUSIEURS
C             ARETES
C               CE CAS EST RARE MAIS PEUT SE PRESENTER POUR DES
C             ELEMENTS COURBES
         IF ( NPL .GT. 2 ) THEN
C           --- ON DEDOUBLE LES POINTS INTERMEDIAIRES
            NDECAL = NPL - 2
            NUAR(NPI+NDECAL) = NUAR(NPI)
            DO 4 L = 1,NPL-2
               NDECAL = NDECAL - 1
               NUAR(NPI-L+NDECAL+1) = NUAR(NPI-L)
               NUAR(NPI-L+NDECAL)   = NUAR(NPI-L)
4           CONTINUE
            NPI = NPI + NPL - 2
         ENDIF
C        --- ON PASSE A LA FACETTE SUIVANTE
2     CONTINUE
C     --- SI NPI<4 L'INTERSECTION SE REDUIT A UNE ARETE OU IL N'Y A
C         PAS D'INTERSECTION
      IF ( NPI .LT. 4 ) THEN
         NPO = 0
         RETURN
      ENDIF
C         ==== ETAPE  2 ==== RANGEMENT ====
C     --- TOUS LES POINTS DE CONTACTES DU PLAN DE COUPE AVEC L'ELE-
C         MENT ONT ETE DETERMINES ET LEUR POINTEUR DANS CUTLST ONT
C         ETE CONSERVES DANS NUAR(1:NPI).
C           UN COUPLE DE NUAR SUCCESSIF TEL QUE L'INDICE DU PREMIER
C         SOIT IMPAIRE DEFINIT UNE ARETE.
C           CES ARETES SONT DISPERSEES DANS L'ELEMENT .ON VA LES
C         METTRE BOUT A BOUT
C         --- AVANT DE COMMENCER CETTE OPERATION ON VERIFIE SI ON N'A
C         PAS CONSTRIT 2 FOIS LA MEME ARETE
      DO 20 K = 1 , NPI-2 , 2
C        --- ARETE DE REFERENCE
         S1 = NUAR(K)
         S2 = NUAR(K+1)
         DO 21 L = K+2 , NPI , 2
C           --- ARETE A TESTER
            T1 = NUAR(L)
            T2 = NUAR(L+1)
            IF ( ( T1.EQ.S1 .AND. T2.EQ.S2 ) .OR.
     +           ( T1.EQ.S2 .AND. T2.EQ.S1 )     ) THEN
C              --- ON VIENT DE RETROUVER LA MEME ARETE
C              --- ON LA DETRUIT
               DO 22 M = L+2 , NPI
                  NUAR(M-2) = NUAR(M)
22             CONTINUE
               NPI = NPI - 2
            ENDIF
21       CONTINUE
20    CONTINUE
C ===
      IF ( NPI .EQ. 2 ) THEN
         NPO = 0
         RETURN
      ENDIF
C ===
      DO 5 K = 1 , NPI-3 , 2
8        NS2 = NUAR(K+1)
C        --- ON VERIFIE QUE L'ON NE TOMBE PAS SUR L'ARETE DE DEPART
         IF ( K.NE.1 .AND. NS2.EQ.NUAR(1) ) THEN
            CALL SWAPI( NUAR(K) , NUAR(K+1) )
            GOTO 8
         ENDIF
         DO 6 L = K+2 , NPI
            IF ( NUAR(L) .EQ. NS2 ) THEN
C              --- ON VIENT DE RETROUVER L'ARETE CONNECTE A CELLE-CI
C              --- ON ECHANGE SA POSITION AVEC CELLE QUI SUIT K
               IF ( MOD(L,2) .EQ. 1 ) THEN
C                 --- C'EST LA PREMIERE EXTREMITE QUI EST CONNECTEE
                  IF ( L .EQ. K+2 ) GOTO 5
                  CALL SWAPI( NUAR(K+2) , NUAR(L) )
                  CALL SWAPI( NUAR(K+3) , NUAR(L+1) )
               ELSE
C                 --- C'EST LA DEUXIEME EXTREMITE QUI EST CONNECTEE
                  CALL SWAPI( NUAR(K+2) , NUAR(L) )
                  IF ( L .EQ. K+3 ) GOTO 5
                  CALL SWAPI( NUAR(K+3) , NUAR(L-1) )
               ENDIF
               GOTO 5
            ENDIF
6        CONTINUE
C        --- SI ON PASSE PAR LA C'EST QUE L'ARETE CONNECTE A L'ARETE
C            COURANTE N'A PAS ETE RETROUVE ... CA PEUT ARRIVER MAIS
C            C'EST RARE !! LE CAS POURRAIT SE PRESENTER POUR DES
C            ELEMENTS COURBES
C        --- MAIS ON NE SE DECOURAGE PAS : ON INVERSE LES ARETES
C            DEJA TROUVEES ET ON RECOMMENCE
C
         NECHEC = NECHEC + 1
         IF ( NECHEC .EQ. 2 ) THEN
            CALL BIP(1)
            PRINT*,' *>> ERREUR ELECUT: N''ARRIVE PAS A COUPER:',IPE
            NPO = 0
            RETURN
         ENDIF
         DO 7 L= 1 , (K+1)/2
            CALL SWAPI( NUAR(L) , NUAR(K+2-L) )
7        CONTINUE
         GOTO 8
5     CONTINUE
C     --- ON ORDONNE LA DERNIERE ARETE
      IF ( NUAR(NPI-2) .NE. NUAR(NPI-1) )
     +                 CALL SWAPI( NUAR(NPI-1) , NUAR(NPI) )
C     --- LA SUCCESSION D'ARETES EST TERMINEE
C     --- ON VERIFIE SI CETTE SUCCESSION D'ARETES FORME UNE BOUCLE
C         FERMEE . CA SERA LE CAS LA PLUPART DU TEMPS .
C           DANS CE CAS ON DETRUIT LA DERNIERE ARETE POUR OUVRIR
C         LA BOUCLE
      IF ( NUAR(NPI) .EQ. NUAR(1) ) NPI= NPI-2
C
C     ==== ETAPE 3 ==== CORRECTION ====
C     --- A CE NIVEAU ON A DONC UNE SUCCESSION D'ARETES
C         ON EN DEDUIT LA SUCCESSION DE POINTS LUI CORRESPONDANT
      NPO = 1
      DO 9 K = 3 , NPI , 2
         NPO = NPO + 1
         NUAR(NPO) = NUAR(K)
9     CONTINUE
C     --- LE DERNIER POINT
      NPO = NPO + 1
      NUAR(NPO) = NUAR(NPI)
C     --- SI LE NOMBRE DE POINTS = 2 C'EST QUE LE PLAN DE COUPE A EF-
C         FLEURE L'ELEMENT SUR UNE ARETE OU PAS COUPE
      IF ( NPO .LE. 2 ) THEN
         NPO = 0
         RETURN
      ENDIF
C     --- ON A DONC UN ENSEMBLE DE POINTS QUI SE SUCCEDENT ET DETER-
C         MINENT UNE SURFACE A L'INTERIEUR
C           POUR POUVOIR UTILISER RANPQ3 IL FAUT AVOIR UN NOMBRE DE
C         POINT EGAL A 3,4,6 OU 8 .SI CE N'EST PAS LE CAS ON
C         AJOUTE DES POINTS INTERMEDIAIRES POUR Y PARVENIR
      IF ( NPO.EQ.5 .OR. NPO.EQ.7 ) THEN
C        --- ON CONSTRUIT UN POINT SUR LE DERNIER SEGMENT
         NUAR(NPO+1) = NUAR(NPO)
         NUAR(NPO) = NAC + 1
         NPO = NPO+1
C        --- INTERPOLATION DU POINT INTERMEDIAIRE
         IAD1 = ABS( NUAR(NPO-2) )
         IAD3 = ABS( NUAR(NPO-1) )
         IAD2 = ABS( NUAR(NPO) )
         X1 = CUTLST(1,IAD1)
         Y1 = CUTLST(2,IAD1)
         Z1 = CUTLST(3,IAD1)
         X2 = CUTLST(1,IAD2)
         Y2 = CUTLST(2,IAD2)
         Z2 = CUTLST(3,IAD2)
         IF ( NPROB .EQ. 4 ) THEN
            S1 = CUTLST(4,IAD1)
            S2 = CUTLST(4,IAD2)
         ENDIF
C
         CUTLST(1,IAD3) = X1 + 0.5*(X2-X1)
         CUTLST(2,IAD3) = Y1 + 0.5*(Y2-Y1)
         CUTLST(3,IAD3) = Z1 + 0.5*(Z2-Z1)
         IF ( NPROB .EQ. 4 ) THEN
            CUTLST(4,IAD3) = S1 + 0.5*(S2-S1)
         ENDIF
C        --- LE POINT INTERMEDIAIRE EST CONSTRUIT
      ENDIF
C     --- SI LE NOMBRE DE POINTS EST EGAL A 6 OU 8 IL FAUT LES
C         RANGER SUIVANT LA CONVENTION MODULEF
      IF ( NPO .EQ. 6 ) THEN
         CALL SWAPI( NUAR(2) , NUAR(5) )
         CALL SWAPI( NUAR(2) , NUAR(3) )
         CALL SWAPI( NUAR(4) , NUAR(5) )
      ELSE IF ( NPO .EQ. 8 ) THEN
         CALL SWAPI( NUAR(7) , NUAR(4) )
         CALL SWAPI( NUAR(2) , NUAR(5) )
         CALL SWAPI( NUAR(7) , NUAR(6) )
         CALL SWAPI( NUAR(2) , NUAR(3) )
      ENDIF
C
C     --- ON RANGE LES COORDONNEES ET LA SOLUTION DANS UN TABLEAU
      DO 10 K = 1 , NPO
         DO 11 L = 1 , 3
            COORP(L,K) = CUTLST( L , ABS( NUAR(K) ) )
11       CONTINUE
         IF ( NPROB .EQ. 4 ) THEN
            SOLU(K) = CUTLST( 4 , ABS( NUAR(K) ) )
         ENDIF
10    CONTINUE
      END
