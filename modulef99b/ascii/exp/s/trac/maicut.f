      SUBROUTINE MAICUT(GEO3,GEO4,LLSARC,CUTLST,NBELEM,SOFTCO,
     +                  GEO5,GEO6,CRIT,FONC)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER UNE COUPE DU MAILLAGE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      LLSARC(I) : = 0 SI L'ARETE I N'EST PAS COUPE
C                  = NUMERO DU DEUXIEME INDICE DE CUTLST OU
C                    L'INTERSECTION AVEC L'ARETE I EST STOCKEE
C
C      CUTLST( 1:3 , I ) : COORDONNEES DE L'INTERSECTION DU PLAN DE
C                          COUPE AVEC L'ARETE
C
C      NBELEM : NOMBRE D'ELEMENTS
C      IOPTRA : OPTIONS DE TRACE
C      SOFTCO : .TRUE. SI SOFTCOPIE
C     ==
C      CRIT = 0 --> COUPE NORMALE
C           = 1 --> COUPE AVEC COULEUR DEPENDANT DU CRITER FONC
C      FONC = FONCTION EXTERNAL SCALAIRE 0<= FONC <= 1
C            FONC(NCGE,COOR)  COOR = COORDONNEE DE L'ELEMENT
C      SI CRIT = 1 --> IL FAUT AUSSI GEO5 ET GEO6
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA- SEPTEMBRE 1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS,EFRONT
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
      INTEGER GEO3(*),GEO4(*),LLSARC(*),NUAR(20),NONO(10),IPFA(10),
     +N(9),COULRF,CRIT,COL(200),BID(2),GEO5(*),NUARE(20),NONOE(20)
      INTEGER S1,S2,T1,T2
      REAL CUTLST(3,*),COORP(3,10),XX(10),YY(10),ZZ(10),GEO6(*),
     +COOR(3,20)
      LOGICAL LSHRNK,SOFTCO
      EXTERNAL COULRF,FONC
C     *** COMMON BIDON : SEUL NV EST UTILISE SI CRIT = 1 ***
      COMMON /COMCHA/ BIDON1(3),NV,BIDON2(4),VALMIN,VALMAX,BIDON3(5)
      REAL BIDON1,BIDON2,BIDON3,VALMIN,VALMAX
C
C === INITIALISATION
      DATA NONO/1,2,3,4,5,6,7,8,9,10/
C
      CALL INBCOL ( NBCOL )
      IF ( CRIT .EQ. 1 .AND. NBCOL .GT. 2 ) THEN
         NV = 200
         CALL INIISO(COL,-1,BID,BID,BID,ITEST)
      ELSE IF ( CRIT .EQ. 1 .AND. NBCOL .LE. 2 ) THEN
         PRINT*,' >> MAICUT :PAS DE CRITER POSSIBLE SUR CE TERMINAL'
         CRIT = -1
         RETURN
      ENDIF
      CALL THICK(0.01)
      IOPT1 = IOPTRA(1)
      IOPT2 = ABS( IOPTRA(2) )
      LSHRNK = .FALSE.
      IF ( IOPT2.GE.10 .AND. IOPT2.LT.20 ) THEN
         IOPT1 = IOPT2 - 10
         IF ( IOPTRA(2) .LT. 0 ) IOPT1 = -IOPT1
      ENDIF
      IOPT = ABS(IOPT1)
      IF ( IOPT.EQ.4 .OR. IOPT.EQ.5 .OR. IOPT.EQ.6 .OR. IOPT.EQ.8 )
     + LSHRNK = .TRUE.
      IPE = -1
      NBFE = 0
      NBSDTR = ISELSD(1)
C ==== BOUCLE SUR LES ELEMENTS
      DO 1  I = 1 , NBELEM
C        --- ON SE TROUVE SUR L'ELEMENT I
         NECHEC = 0
         IPE = IPE + NBFE + 2
         NBFE = GEO3(IPE)
C
         NREFE = GEO3(IPE+NBFE+1)
C        === SD SELECTIONNE OU PAS ===
         IF ( NBSDTR .NE. 0 ) THEN
            DO 100 K = 1 , NBSDTR
               IF ( ISELSD(K+1) .EQ. NREFE ) GOTO 101
  100       CONTINUE
C           === NE PAS DESSINER ===
            GOTO 1
         ENDIF
C
  101    CONTINUE
C
         NPI = 0
C
C        ==== ETAPE 1 ====  INTERSECTION ====
C        --- EXPLORATION DES FACES DE L'ELEMENT I
         DO 2  J = 1 , NBFE
            IPF = ABS(GEO3(J+IPE)) + 1
            NBRAR = ABS(GEO4(IPF))
            NPL = 0
C           --- EXPOLRATION DES ARETES DE LA FACE J DE L'ELEMENT I
            DO 3 K = 1 , NBRAR
               IPA = IPF+K
               NUAGLO = ABS( GEO4( IPA ) )
               IF ( LLSARC(NUAGLO) .EQ. 0 )  GOTO 3
               NPI = NPI + 1
               NPL = NPL + 1
               NUAR(NPI) = LLSARC(NUAGLO)
3           CONTINUE
C           --- PRECAUTION POUR LES ARETES COUPEES PRES DE LEURS EXTRE-
C               MITE : UN MEME POINT RISQUE D'APPARTENIR A DEUX ARETES
C               DIFFERENTES DE LA MEME FACETTE ; IL FAUT ALORS EN
C               ELIMINER UN
19          CONTINUE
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
18                         CONTINUE
                           NPI = NPI - 1
                           NPL = NPL - 1
                           GOTO 19
                        ENDIF
                     ENDIF
17                CONTINUE
               ENDIF
16          CONTINUE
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
C                ELEMENTS COURBES MAIS AUSSI POUR DES ARETES EXTREM.
            IF ( NPL .GT. 2 ) THEN
C              --- ON DEDOUBLE LES POINTS INTERMEDIAIRES
               NDECAL = NPL - 2
               NUAR(NPI+NDECAL) = NUAR(NPI)
               DO 4 L = 1,NPL-2
                  NDECAL = NDECAL - 1
                  NUAR(NPI-L+NDECAL+1) = NUAR(NPI-L)
                  NUAR(NPI-L+NDECAL)   = NUAR(NPI-L)
4              CONTINUE
               NPI = NPI + (NPL-2)
            ENDIF
C           --- ON PASSE A LA FACETTE SUIVANTE
2        CONTINUE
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
22                CONTINUE
                  NPI = NPI - 2
               ENDIF
21          CONTINUE
20       CONTINUE
         IF ( NPI .EQ. 2 ) GOTO 1
         DO 5 K = 1 , NPI-3 , 2
8           NS2 = NUAR(K+1)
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
6           CONTINUE
C           --- SI ON PASSE PAR LA C'EST QUE L'ARETE CONNECTE A L'ARETE
C               COURANTE N'A PAS ETE RETROUVE ... CA PEUT ARRIVER MAIS
C               C'EST RARE !! LE CAS POURRAIT SE PRESENTER POUR DES
C               ELEMENTS COURBES
C           --- MAIS ON NE SE DECOURAGE PAS : ON INVERSE LES ARETES
C               DEJA TROUVEES ET ON RECOMMENCE
C
            NECHEC = NECHEC + 1
            IF ( NECHEC .EQ. 2 ) THEN
               CALL BIP(1)
               PRINT*,' *>> ERREUR MAICUT: N''ARRIVE PAS A COUPER:',I
               GOTO 1
            ENDIF
            DO 7 L= 1 , (K+1)/2
               CALL SWAPI( NUAR(L) , NUAR(K+2-L) )
7           CONTINUE
            GOTO 8
5        CONTINUE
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
9        CONTINUE
C        --- LE DERNIER POINT
         NPO = NPO + 1
         NUAR(NPO) = NUAR(NPI)
C        --- SI LE NOMBRE DE POINTS = 2 C'EST QUE LE PLAN DE COUPE A EF-
C            FLEURE L'ELEMENT SUR UNE ARETE ON PASSE A L'ELEMENT SUIVANT
         IF ( NPO .EQ. 2 ) GOTO 1
C        --- ON EXTRAIT LES COORDONNEES DU POLYGONE
         DO 10 K = 1 , NPO
               XX(K) = CUTLST( 1 , ABS( NUAR(K) ) )
               YY(K) = CUTLST( 2 , ABS( NUAR(K) ) )
               ZZ(K) = CUTLST( 3 , ABS( NUAR(K) ) )
10       CONTINUE
C        --- CORRECTION DES COORDONNEES SI SHRINK
         IF ( LSHRNK )THEN
            DO 11 K = 1 , NPO
               COORP(1,K) = XX(K)
               COORP(2,K) = YY(K)
               COORP(3,K) = ZZ(K)
  11        CONTINUE
            CALL COPOSH (NPO,COORP,3,SHRINK)
            DO 12 K = 1 , NPO
               XX(K) = COORP(1,K)
               YY(K) = COORP(2,K)
               ZZ(K) = COORP(3,K)
  12        CONTINUE
         ENDIF
C        ==== ETAPE 4 === TRACE ===
         IF ( CRIT .EQ. 1 ) THEN
            CALL COOREL(IPE,GEO3,GEO4,GEO5,NCGE,IPFA,
     +      NBFC,NUARE,NBARET,NONOE,NPNT,EFRONT)
            CALL COORPO(NPNT,NONOE,GEO6,COOR)
            NC = NINT((ABS(FONC(NCGE,COOR))**.75)*200)
            IF ( NC .LE. 0 ) NC = 1
            IF ( NC .GT. 200 ) NC = 200
            ICOLF = COL(NC)
            ICOLC = 0
         ELSE
            IF ( NBCOL .GT. 2 ) THEN
               ICOLF = COULRF(NREFE)
               ICOLC = COULRF(NREFE+5)
            ELSE
               IF ( REMPLI ) THEN
                  ICOLF = 0
                  ICOLC = 1
               ELSE
                  ICOLF = 1
                  ICOLC = 0
               ENDIF
            ENDIF
         ENDIF
         IFLAG = 0
         IF ( IOPT1.LT.0 .OR. LSHRNK ) IFLAG = 2
         CALL POLY3F(XX,YY,ZZ,NPO,ICOLF,ICOLC,IFLAG)
1     CONTINUE
      END
