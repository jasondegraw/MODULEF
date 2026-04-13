      SUBROUTINE DRWCUT(GEO3,GEO4,LLSARC,CUTLST,NACP1,VALEUR,NEQUI,
     +                 NBELEM,NBAP1,COL,ITRAIT,IOPTRA,IMARQ,SOFTCO,VMAX)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER LES EQUIPOTENTIELS SUR UNE COUPE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      LLSARC(I) : = 0 SI L'ARETE I N'EST PAS COUPE
C                  = NUMERO DU DEUXIEME INDICE DE CUTLST OU
C                    L'INTERSECTION AVEC L'ARETE I EST STOCKEE
C
C      CUTLST( 1:3 , I ) : COORDONNEES DE L'INTERSECTION DU PLAN DE
C                          COUPE AVEC L'ARETE
C      CUTLST( 4 , I )   : SOLUTION AU POINT D'INTERSECTION
C
C      NACP1  : NOMBRE D'ARETES COUPEES
C      NBAP1  : NOMBRE D'ARETES+1
C      NBELEM : NOMBRE D'ELEMENTS
C      VALEUR : VALEUR DES ISOVALEURS
C      NEQUI  : NOMBRE D'EQUIPOTENTIELS
C      ITRAIT : TYPE DE TRAIT POUR LES ISOVALEURS
C      IOPTRA : OPTIONS DE TRACE
C      SOFTCO : .TRUE. SI SOFTCOPIE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA- SEPTEMBRE 1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      EXTERNAL COULRF
      INTEGER GEO3(*),GEO4(*),LLSARC(NBAP1),COL(NEQUI),NUAR(20),NONO(10)
     +        ,OPTION,N(9),IMARQ(*),IOPTRA(*),COULRF
      REAL CUTLST(4,NACP1),VALEUR(NEQUI),COORP(3,10),SOLU(10),XX(50),
     +          YY(50),ZZ(50),SOL(50)
      LOGICAL LSHRNK,SOFTCO
      COMMON/ COMCHA /BBID1(10),SHRINK,BBID2(4)
C
C === INITIALISATION
      DATA NONO/1,2,3,4,5,6,7,8,9,10/
      CALL THICK(0.01)
      NAC = NACP1-1
      IOPT1 = IOPTRA(1)
      NUM = IOPTRA(7)
      ITRAIT = IOPTRA(6)
      CALL INBCOL ( NBCOL )
      OPTION = IOPTRA(8)
      IF ( NBCOL .LT. 8 ) OPTION = 0
      IOPT = ABS(IOPT1)
      LSHRNK = .FALSE.
      IF ( IOPT.EQ.4 .OR. IOPT.EQ.5 .OR. IOPT.EQ.6 .OR. IOPT.EQ.8 )
     + LSHRNK = .TRUE.
      IPE = -1
      NBFE = 0
C ==== BOUCLE SUR LES ELEMENTS
      DO 1  I = 1 , NBELEM
C        --- ON SE TROUVE SUR L'ELEMENT I
         IPE = IPE + NBFE + 2
         NC = GEO3(IPE)
         NBFE = NC - ( NC/10 )*10
         NPI = 0
C
C        ==== ETAPE 1 ====  INTERSECTION ====
C        --- EXPLORATION DES FACES DE L'ELEMENT I
         DO 2  J = 1 , NBFE
            IPF = ABS(GEO3(J+IPE)) + 1
            NBRAR = ABS(GEO4(IPF))
            NPL = 0
C           --- EXPOLRATION DES ARETES DE FACE J DE L'ELEMENT I
            DO 3 K = 1 , NBRAR
               IPA = IPF+K
               NUAGLO = ABS( GEO4( IPA ) )
               IF ( LLSARC(NUAGLO) .EQ. 0 )  GOTO 3
               NPI = NPI + 1
               NPL = NPL + 1
               NUAR(NPI) = LLSARC(NUAGLO)
    3       CONTINUE
C           --- PRECAUTION POUR LES ARETES COUPEES PRES DE LEURS EXTRE-
C               MITE : UN MEME POINT RISQUE D'APPARTENIR A DEUX ARETES
C               DIFFERENTES DE LA MEME FACETTE ; IL FAUT ALORS EN
C               ELIMINER UN
   19       CONTINUE
            DO 16 K = NPI-NPL+1 , NPI
               IF ( NUAR(K) .LT. 0 ) THEN
C                 --- ARETE COUPEE A SON EXTREMITE
                  DO 17 L = K+1 , NPI
                     IF ( NUAR(L) .LT . 0 ) THEN
C                       --- EN VOICI UNE AUTRE COUPEE A SON EXTREMITE
                        IF ( NUAR(K) .EQ. NUAR(L) )THEN
C                          --- C'EST LE MEME POINT
C                          --- ON DETRUIT LE DEUXIEME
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
C           --- SI LA FACETTE N'A QU'UN POINT DE CONTACT AVEC LE PLAN
C                  DE COUPE ON N'EN TIENDRA PAS COMPTE :
            IF ( NPL .EQ. 1 ) NPI = NPI - 1
C            --- SI LE NOMBRE DE POINTS DE CONTACTE EST  >2  IL FAUT
C                DEFINIR DES POINTS INTERMEDIAIRES POUR LA RAISON
C                SUIVANTE :
C                POUR DEFINIR LES ARETES ( UN PEU PLUS LOIN ) ON PRENDRA
C                DANS LE TABLEAU NUAR() DEUX ELEMENTS SUCCESSIF D'INDICE
C                IMPAIRE-PAIRE ( DANS CET ORDRE )
C                  SI IL Y A UNIQUEMENT DEUX POINTS ILS DEFINISENT UNE
C                ARETE . SI IL Y A PLUS DE 2 POINT IL'Y A DONC PLUSIEURS
C                ARETES
C                  CE CAS EST RARE MAIS PEUT SE PRESENTER POUR DES
C                ELEMENTS COURBES
            IF ( NPL .GT. 2 ) THEN
C              --- ON DEDOUBLE LES POINTS INTERMEDIAIRES
               NDECAL = NPL - 2
               NUAR(NPI+NDECAL) = NUAR(NPI)
               DO 4 L = 1,NPL-2
                  NDECAL = NDECAL - 1
                  NUAR(NPI-L+NDECAL+1) = NUAR(NPI-L)
                  NUAR(NPI-L+NDECAL)   = NUAR(NPI-L)
    4          CONTINUE
               NPI = NPI + NDECAL
            ENDIF
C           --- ON PASSE A LA FACETTE SUIVANTE
    2    CONTINUE
C        --- SI NPI<4 L'INTERSECTION SE REDUIT A UNE ARETE OU IL N'Y A
C            PAS D'INTERSECTION ==> ON PASSE A L'ELEMENT SUIVANT
         IF ( NPI .LT. 4 ) GOTO 1
C
C        ==== ETAPE  2 ==== RANGEMENT ====
C        --- TOUS LES POINTS DE CONTACTES DU PLAN DE COUPE AVEC L'ELE-
C            MENT ONT ETE DETERMINES ET LEUR POINTEUR DANS CUTLST ONT
C            ETE CONSERVES DANS NUAR(1:NPI).
C              UN COUPLE DE NUAR SUCCESSIF TEL QUE L'INDICE DU PREMIER
C            SOIT IMPAIRE DEFINIT UNE ARETE.
C              CES ARETES SONT DISPERSEES DANS L'ELEMENT .ON VA LES
C            METTRE BOUT A BOUT
C
C        --- AVANT DE COMMENCER CETTE OPERATION ON VERIFIE SI ON N'A
C            PAS CONSTRIT 2 FOIS LA MEME ARETE
         DO 20 K = 1 , NPI-2 , 2
C           --- ARETE DE REFERENCE
            S1 = NUAR(K)
            S2 = NUAR(K+1)
            DO 21 L = K+2 , NPI , 2
C              --- ARETE A TESTER
               T1 = NUAR(L)
               T2 = NUAR(L+1)
               IF ( ( T1.EQ.S1 .AND. T2.EQ.S2 ) .OR.
     +              ( T1.EQ.S2 .AND. T2.EQ.S1 )     ) THEN
C                 --- ON VIENT DE RETROUVER LA MEME ARETE
C                 --- ON LA DETRUIT
                  DO 22 M = L+2 , NPI
                     NUAR(M-2) = NUAR(M)
   22             CONTINUE
                  NPI = NPI - 2
               ENDIF
   21       CONTINUE
   20    CONTINUE
         IF ( NPI .EQ. 2 ) GOTO 1
         DO 5 K = 1 , NPI-3 , 2
    8       NS2 = NUAR(K+1)
C           --- ON VERIFIE QUE L'ON NE TOMBE PAS SUR L'ARETE DE DEPART
            IF ( K.NE.1 .AND. NS2.EQ.NUAR(1) ) THEN
               CALL SWAPI( NUAR(K) , NUAR(K+1) )
               GOTO 8
            ENDIF
            DO 6 L = K+2 , NPI
               IF ( NUAR(L) .EQ. NS2 ) THEN
C                 --- ON VIENT DE RETROUVER L'ARETE CONNECTE A CELLE-CI
C                 --- ON ECHANGE SA POSITION AVEC CELLE QUI SUIT K
                  IF ( MOD(L,2) .EQ. 1 ) THEN
C                    --- C'EST LA PREMIERE EXTREMITE QUI EST CONNECTEE
                     IF ( L .EQ. K+2 ) GOTO 5
                     CALL SWAPI( NUAR(K+2) , NUAR(L) )
                     CALL SWAPI( NUAR(K+3) , NUAR(L+1) )
                  ELSE
C                    --- C'EST LA DEUXIEME EXTREMITE QUI EST CONNECTEE
                     CALL SWAPI( NUAR(K+2) , NUAR(L) )
                     IF ( L .EQ. K+3 ) GOTO 5
                     CALL SWAPI( NUAR(K+3) , NUAR(L-1) )
                  ENDIF
                  GOTO 5
               ENDIF
    6       CONTINUE
C           --- SI ON PASSE PAR LA C'EST QUE L'ARETE CONNECTE A L'ARETE
C               COURANTE N'A PAS ETE RETROUVE ... CA PEUT ARRIVER MAIS
C               C'EST RARE !! LE CAS POURRAIT SE PRESENTER POUR DES
C               ELEMENTS COURBES
C           --- MAIS ON NE SE DECOURAGE PAS : ON INVERSE LES ARETES
C               DEJA TROUVEES ET ON RECOMMENCE
C
            DO 7 L= 1 , (K+1)/2
               CALL SWAPI( NUAR(L) , NUAR(K+2-L) )
    7       CONTINUE
            GOTO 8
    5    CONTINUE
C        --- ON ORDONNE LA DERNIERE ARETE
         IF ( NUAR(NPI-2) .NE. NUAR(NPI-1) )
     +                    CALL SWAPI( NUAR(NPI-1) , NUAR(NPI) )
C        --- LA SUCCESSION D'ARETES EST TERMINEE
C        --- ON VERIFIE SI CETTE SUCCESSION D'ARETES FORME UNE BOUCLE
C            FERMEE . CA SERA LE CAS LA PLUPART DU TEMPS .
C              DANS CE CAS ON DETRUIT LA DERNIERE ARETE POUR OUVRIR
C            LA BOUCLE
         IF ( NUAR(NPI) .EQ. NUAR(1) ) NPI= NPI-2
C
C        ==== ETAPE 3 ==== CORRECTION ====
C        --- A CE NIVEAU ON A DONC UNE SUCCESSION D'ARETES
C            ON EN DEDUIT LA SUCCESSION DE POINTS LUI CORRESPONDANT
         NPO = 1
         DO 9 K = 3 , NPI , 2
            NPO = NPO + 1
            NUAR(NPO) = NUAR(K)
    9    CONTINUE
C        --- LE DERNIER POINT
         NPO = NPO + 1
         NUAR(NPO) = NUAR(NPI)
C        --- SI LE NOMBRE DE POINTS = 2 C'EST QUE LE PLAN DE COUPE A EF-
C            FLEURE L'ELEMENT SUR UNE ARETE ON PASSE A L'ELEMENT SUIVANT
         IF ( NPO .EQ. 2 ) GOTO 1
C        --- ON A DONC UN ENSEMBLE DE POINTS QUI SE SUCCEDENT ET DETER-
C            MINENT UNE SURFACE A L'INTERIEUR
C              POUR POUVOIR UTILISER RANPQ3 IL FAUT AVOIR UN NOMBRE DE
C            POINT EGAL A 3,4,6 OU 8 .SI CE N'EST PAS LE CAS ON
C            AJOUTE DES POINTS INTERMEDIAIRES POUR Y PARVENIR
         IF ( NPO.EQ.5 .OR. NPO.EQ.7 ) THEN
C           --- ON CONSTRUIT UN POINT SUR LE DERNIER SEGMENT
            NUAR(NPO+1) = NUAR(NPO)
            NUAR(NPO) = NAC + 1
            NPO = NPO+1
C           --- INTERPOLATION DU POINT INTERMEDIAIRE
            IAD1 = ABS( NUAR(NPO-2) )
            IAD3 = ABS( NUAR(NPO-1) )
            IAD2 = ABS( NUAR(NPO) )
            X1 = CUTLST(1,IAD1)
            Y1 = CUTLST(2,IAD1)
            Z1 = CUTLST(3,IAD1)
            X2 = CUTLST(1,IAD2)
            Y2 = CUTLST(2,IAD2)
            Z2 = CUTLST(3,IAD2)
            S1 = CUTLST(4,IAD1)
            S2 = CUTLST(4,IAD2)
C
            CUTLST(1,IAD3) = X1 + 0.5*(X2-X1)
            CUTLST(2,IAD3) = Y1 + 0.5*(Y2-Y1)
            CUTLST(3,IAD3) = Z1 + 0.5*(Z2-Z1)
            CUTLST(4,IAD3) = S1 + 0.5*(S2-S1)
C           --- LE POINT INTERMEDIAIRE EST CONSTRUIT
         ENDIF
C        --- SI LE NOMBRE DE POINTS EST EGAL A 6 OU 8 IL FAUT LES
C            RANGER SUIVANT LA CONVENTION MODULEF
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
C        --- ON RANGE LES COORDONNEES ET LA SOLUTION DANS UN TABLEAU
C            LOCAL POUR L'ENVOYER DANS RANPQ3
         DO 10 K = 1 , NPO
            DO 11 L = 1 , 3
               COORP(L,K) = CUTLST( L , ABS( NUAR(K) ) )
   11       CONTINUE
            SOLU(K) = CUTLST( 4 , ABS( NUAR(K) ) )
   10    CONTINUE
C        --- CODE GEOMETRIQUE DE L'ELEMENT
         IF ( NPO.EQ.3 .OR. NPO.EQ.6 ) THEN
            NCGE = 3
         ELSE
            NCGE = 4
         ENDIF
C        --- CORRECTION DES COORDONNEES SI SHRINK
      IF ( LSHRNK ) CALL COPOSH (NPO,COORP,3,SHRINK)
C
C        ==== ETAPE 4 === TRACE ===
         CALL RANPQ3(NCGE,NPO,NONO,NPO,NONO,COORP,SOLU,XX,YY,ZZ,SOL,
     +               NTRI )
         IAD=1
         DO 13 J=1,NTRI
            CALL COLIS3 (XX(IAD),YY(IAD),ZZ(IAD),SOL(IAD),
     +                   VALEUR,COL,NEQUI,ITRAIT,OPTION,IMARQ,NUM,VMAX)
            IAD = IAD+3
   13    CONTINUE
C        -- TRACE DE CONTOUR SUIVANT L'OPTION
         IF ( IOPT1 .LT. 0 .OR. LSHRNK ) THEN
            IF ( NPO.EQ.3 .OR. NPO.EQ.4 ) THEN
               DO 14 J = 1 , NPO
                  N(J) = J
   14          CONTINUE
            ELSE IF ( NPO .EQ. 6 ) THEN
               N(2) = 4
               N(3) = 2
               N(4) = 5
               N(5) = 3
               N(6) = 6
            ELSE IF ( NPO .EQ. 8 ) THEN
               N(2) = 5
               N(3) = 2
               N(4) = 6
               N(5) = 3
               N(6) = 7
               N(7) = 4
               N(8) = 8
            ENDIF
C           ---- ON TRACE LE CONTOUR DU MAILLAGE
          IF ( IOPT1.LT.0 .OR. LSHRNK ) THEN
            CALL LIGH3(-1,-1,COULRF(-2))
            ENDIF
            CALL MOV3TO( COORP(1,1),COORP(2,1),COORP(3,1) )
            DO 15 J=2,NPO
               CALL LIN3TO( COORP(1,N(J)),COORP(2,N(J)),COORP(3,N(J)) )
   15       CONTINUE
            CALL LIN3TO( COORP(1,1),COORP(2,1),COORP(3,1) )
          ENDIF
C         --- C'EST TERMINE POUR L'ELEMENT I
    1 CONTINUE
      END
