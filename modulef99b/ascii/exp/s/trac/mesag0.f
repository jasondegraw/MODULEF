      SUBROUTINE MESAG0(OBJET,ORDRE,M)
C ======================================================================
C BUT : ENVOYER LE MESSAGE 'ORDRE' A 'OBJET'
C ======================================================================
C ENTREE : OBJET , ORDRE
C SORTIE : NEANT
C
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA AVRIL 1988
C ======================================================================
C
      PARAMETER ( PI = 3.14159 )
      CHARACTER*(*) OBJET,ORDRE
      CHARACTER*50 TEXT
      INTEGER PILE,IROT,STEREO,NFACE(20),NARETE(20),NPOINT(20),EFRONT,
     +COULRF
      REAL COORCG(3),COOR(3,40),CUBLOU(2,3),OBSLOU(3),PVULOU(3),
     +NEWOBS(3),XMSQ(4),YMSQ(4),CGEL(3)
      REAL V1(3),V2(3),V3(3)
      CHARACTER*7 CSIGNE(-1:1),BUF7
      EXTERNAL CRIQUA,COULRF
      LOGICAL CUT
      SAVE IROT,OBSLOU,PVULOU,IMOVE
C
      INTEGER M(*)
C ****** GEOM
      COMMON/ALGEOM/NGEOM,NGEO0,IAGEO0,LGEO0,
     +                    NGEO1,IAGEO1,LGEO1,
     +                    NGEO2,IAGEO2,LGEO2,
     +                    NGEO3,IAGEO3,LGEO3,
     +                    NGEO4,IAGEO4,LGEO4,
     +                    NGEO5,IAGEO5,LGEO5,
     +                    NGEO6,IAGEO6,LGEO6,
     +                    NGEO7,IAGEO7,LGEO7
C
      COMMON/ALNOPO/NNOPO,NNOP0,IANOP0,LNOP0,
     +                    NNOP1,IANOP1,LNOP1,
     +                    NNOP2,IANOP2,LNOP2,
     +                    NNOP3,IANOP3,LNOP3,
     +                    NNOP4,IANOP4,LNOP4,
     +                    NNOP5,IANOP5,LNOP5
C =======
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
C =======
      COMMON/ COMTGZ /IEZOOM,CUBE(2,3),PVUZOO(3),ALFZOO,BETZOO
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     &                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     &                PILE(10),IDEP
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     &                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     &                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON /COMCHA/ BIDON1(3),NV,BIDON2(4),VALMIN,VALMAX,BIDON3(5)
      REAL BIDON1,BIDON2,BIDON3,VALMIN,VALMAX

      REAL IX,IY,IZ
C
C ****************************
      DATA  CSIGNE / 'NUL    ','POSITIF','NEGATIF'/
C ***************************
   10 FORMAT(' WARNING MESAG0 >> OBJET ',A,' N''EXISTE PAS')
   20 FORMAT(' WARNING MESAG0 >> ORDRE: ',A,' N''EXISTE PAS POUR OBJET:'
     + ,A)
   30 FORMAT(' >> PAS DE STEREO POSSIBLE SUR CE TERMINAL',/,
     +'  IL FAUT TRAVALLER EN MODE BORROW SUR UN TERMINAL DISPOSANT',/,
     +'  DE PLUS DE 256 COULEURS' )
   40 FORMAT(' >> LE PLAN DE COUPE PROPOSE NE COUPE PAS L''OBJET.')
   50 FORMAT(' >> INFORMATION SUR LA SD NOPO EN MEMOIRE',/,
     +       '    NE CONTIENT PAS LES DERNIERES MODIFICATIONS',/)
   60 FORMAT(' >> LOUPE TROP PETITE')
   70 FORMAT(' >> INFO SUR L''ELEMENT:',/,
     +'   POINTEUR DANS GEO3 = ',I8,/,
     +'   NUMEROS DES POINTS: ',I6,I6,I6,I6,/,
     +'                       ',I6,I6,I6,I6)
   72 FORMAT(' >> COORDONNES DES POINTS:')
   74 FORMAT('    ',G9.3,G9.3,G9.3)
C
      IMP = IINFO('I')
C
C ======================================================================
C     OBJET = DESSIN DE REFEXX
C ======================================================================
      IF ( OBJET .EQ. 'DESSIN DE REFEXX' ) THEN
C
         IF ( ORDRE .EQ. 'EFFACE TOI' ) THEN
            CALL EFFFEG(1)
C ==
         ELSE IF ( ORDRE .EQ. 'AFFICHE TOI PREMIERE FOIS' ) THEN
            IROT = 0
            IPAS = 1
            IMOVE = 0
            ROTVS(1) = .FALSE.
            ROTVP(1) = .FALSE.
            ROTVP(2) = .FALSE.
            ROTVS(5) = .FALSE.
            ROTATE = .TRUE.
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
C            CALL BIP(1)
            CALL REFECO
     +      ('L''OBJET EST CALCULE; RAFRAICHIR POUR LE VOIR.')
            ROTATE = .FALSE.
C ==
         ELSE IF ( ORDRE .EQ. 'RECALCULE TOUT' ) THEN
            CALL REFECO('> CONSTRUCTION DE LA FRONTIERE')
            CALL LARGPO(M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IALSSD))
            CALL REFECO('> MISE A JOUR DES POINTEURS')
            NBF = M(IAGEO2+3)
            NBFF = M(IAGEO2+12)
            CALL READRE(1,'LSPO',IALSPO,NBFF,M,ISORT)
            CALL COPNFR(NBF,M(IAGEO4),M(IALSPO))
            CALL READRE(1,'PNFA',IAPNFA,NBF,M,ISORT)
            CALL GEO4PN(NBF,M(IAGEO4),M(IAPNFA))
C
            CALL EFFFEG(1)
            IROT = 0
            IPAS = 1
            ROTVS(1) = .FALSE.
            ROTVP(1) = .FALSE.
            ROTVP(2) = .FALSE.
            ROTVS(5) = .FALSE.
            IMOVE = 0
            ROTATE = .TRUE.
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            ROTATE = .FALSE.
            CALL REFECO(' ')
C ==
         ELSE IF ( ORDRE .EQ. 'RAFRAICHIS TOI' .OR.
     +             ORDRE .EQ. 'AFFICHE TOI' ) THEN
            IF ( IMOVE .NE. 0  ) THEN
               ROTATE = .TRUE.
               IMAP = PILE(NUMBER) - 1
               IF ( IMAP .EQ. 0 ) IMAP = 5
               IMAS = PILE(NUMBER)
               IMASS = IMAS + 1
               IF ( IMASS .EQ. 6 ) IMASS = 1
               ROTVS(IMAP) = .TRUE.
               ROTVP(IMAS) = .TRUE.
               ROTVS(IMAS) = .TRUE.
               ROTVP(IMASS) = .TRUE.
               IROT = 0
               IMOVE = 0
            ENDIF
            CALL EFFFEG(1)
            IPAS = 2
            CALL REFECO('> JE REDESSINE L''OBJET')
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            ROTATE = .FALSE.
            CALL REFECO(' ')
C ==
          ELSE IF ( ORDRE .EQ. 'AFFICHE TOI SI TOURNE' ) THEN
            IF ( .NOT. ROTATE ) RETURN
            IMAP = PILE(NUMBER) - 1
            IF ( IMAP .EQ. 0 ) IMAP = 5
            IMAS = PILE(NUMBER)
            IMASS = IMAS + 1
            IF ( IMASS .EQ. 6 ) IMASS = 1
            ROTVS(IMAP) = .TRUE.
            ROTVP(IMAS) = .TRUE.
            ROTVS(IMAS) = .TRUE.
            ROTVP(IMASS) = .TRUE.
            IROT = 0
            CALL EFFFEG(1)
            IPAS = 2
            IMOVE = 0
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            ROTATE = .FALSE.
C ==
           ELSE IF ( ORDRE .EQ. 'AFFICHE TOI SI ZOOM' ) THEN
            IF ( .NOT. ZOOM ) RETURN
            IMAS = PILE(NUMBER)
            PILE(NUMBER) = PILE(NUMBER) - 1
            IF ( PILE(NUMBER) .EQ. 0 ) PILE(NUMBER) = 5
            IMAP = PILE(NUMBER)
            IMASS = IMAS + 1
            IF ( IMASS .EQ. 6 ) IMASS = 1
            ROTVS(IMAP) = .FALSE.
            ROTVP(IMAS) = .FALSE.
            ROTVS(IMAS) = .TRUE.
            ROTVP(IMASS) = .TRUE.
            PILE(NUMBER) = PILE(NUMBER) + 1
            IF ( PILE(NUMBER) .EQ. 6 ) PILE(NUMBER) = 1
            CALL EFFFEG(1)
            IPAS = 2
            IF ( IMOVE .NE. 0  ) THEN
               ROTATE = .TRUE.
            ELSE
               ROTATE = .FALSE.
            ENDIF
            IMOVE = 0
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            ROTATE = .FALSE.
            ZOOM = .FALSE.
C ==
         ELSE IF ( ORDRE .EQ. 'AFFICHE TOI AVEC ZOOM ECRAN' ) THEN
            IMAP = PILE(NUMBER)
            PILE(NUMBER) = PILE(NUMBER) + 1
            IF ( PILE(NUMBER) .EQ. 6 ) PILE(NUMBER) = 1
            IMAS = PILE(NUMBER)
            IMASS = IMAS + 1
            IF ( IMASS .EQ. 6 ) IMASS = 1
            ROTVS(IMAP) = .FALSE.
            ROTVP(IMAS) = .FALSE.
            ROTVS(IMAS) = .TRUE.
            ROTVP(IMASS) = .TRUE.
            CALL EFFFEG(1)
            PILE(NUMBER) = PILE(NUMBER) - 1
            IF ( PILE(NUMBER) .EQ. 0 ) PILE(NUMBER) = 5
            CALL ZOOMDF(XZOOM(1),XZOOM(2),XZOOM(3),XZOOM(4),
     +                  OBSS(1),PVUU(1),IVERTC,ALPHAC)
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
C            IPAS = 2   OPTIMISEUR
            IMOVE = 0
            ROTATE = .FALSE.
C            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
C     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            RETURN
C ==
         ELSE IF ( ORDRE .EQ. 'AFFICHE LE DESSIN SUIVANT' ) THEN
            PILE(NUMBER) = PILE(NUMBER) + 1
            IF ( PILE(NUMBER) .GT. 5 ) PILE(NUMBER) = 1
            CALL EFFFEG(1)
            IPAS = 2
            ROTATE = ROTVS(PILE(NUMBER))
            CALL REFECO('> JE DESSINE LA VUE SUIVANTE')
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            IMOVE = 0
            ROTATE = .FALSE.
            CALL REFECO(' ')
C ==
         ELSE IF ( ORDRE .EQ. 'AFFICHE LE DESSIN PRECEDANT' ) THEN
            PILE(NUMBER) = PILE(NUMBER) - 1
            IF ( PILE(NUMBER) .EQ. 0 ) PILE(NUMBER) = 5
            CALL EFFFEG(1)
            IPAS = 2
            ROTATE = ROTVP(PILE(NUMBER))
            CALL REFECO('> JE DESSINE LA VUE PRECEDANTE')
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            IMOVE = 0
            ROTATE = .FALSE.
            CALL REFECO(' ')
C ==
         ELSE IF ( ORDRE .EQ. 'AFFICHE VUE STANDARD' ) THEN
            IMAP = PILE(NUMBER)
            PILE(NUMBER) = PILE(NUMBER) + 1
            IF ( PILE(NUMBER) .EQ. 6 ) PILE(NUMBER) = 1
            IMAS = PILE(NUMBER)
            IMASS = IMAS + 1
            IF ( IMASS .EQ. 6 ) IMASS = 1
            ROTVS(IMAP) = .TRUE.
            ROTVP(IMAS) = .TRUE.
            ROTVS(IMAS) = .TRUE.
            ROTVP(IMASS) = .TRUE.
            PILE(NUMBER) = PILE(NUMBER) - 1
            IF ( PILE(NUMBER) .EQ. 0 ) PILE(NUMBER) = 5
            CALL EFFFEG(1)
            CALL TRASTD
            IPAS = 2
            ROTATE = .TRUE.
            CALL REFECO('> JE DESSINE UNE VUE STANDARD')
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
            CALL REFECO(' ')
            IMOVE = 0
            ROTATE = .FALSE.
C
C ========= !! ROTATION COMPOSEE --> HORIZONTALE AVANT LA VERTICALE ===
         ELSE IF ( ORDRE .EQ. 'VERS LA DROITE' ) THEN
            IEZOOM = 3
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
            IROT = 1
            IMOVE = 1
            ROTATE = .TRUE.
C ==
         ELSE IF ( ORDRE .EQ. 'VERS LA GAUCHE' ) THEN
            IEZOOM = 4
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
            IROT = 1
            IMOVE = 1
            ROTATE = .TRUE.
C ==
         ELSE IF ( ORDRE .EQ. 'VERS LE HAUT' ) THEN
            IEZOOM = 5
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
            IMOVE = 1
            ROTATE = .TRUE.
C ==
         ELSE IF ( ORDRE .EQ. 'VERS LE BAS' ) THEN
            IEZOOM = 6
            IMOVE = 1
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
            ROTATE = .TRUE.
C ======================================================================
         ELSE IF ( ORDRE .EQ. 'PLUS PRES' ) THEN
            IEZOOM = 7
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
            ZOOM = .TRUE.
C ==
         ELSE IF ( ORDRE .EQ. 'PLUS LOIN' ) THEN
            IEZOOM = 8
            CALL TRNOM3(IOPTRA,ANGLEH,ANGLEV)
            ZOOM = .TRUE.
C ==     =================
         ELSE IF ( ORDRE .EQ. 'VUE STEREO' ) THEN
            DISTOR = 1.
            ISTER = STEREO(.TRUE.,DISTOR)
            IF ( ISTER .NE. 0 ) THEN
               WRITE(IMP,30)
               LSTERE = .FALSE.
            ELSE
               LSTERE = .TRUE.
            ENDIF
            ISTER = STEREO(.FALSE.,DISTOR)
            RETURN
C ==
         ELSE IF ( ORDRE .EQ. 'ANNULE VUE STEREO' ) THEN
            ISTER = STEREO(.FALSE.,DISTOR)
            LSTERE = .FALSE.
C
C =====================================================================
         ELSE IF ( ORDRE .EQ. 'DESSINE LA COUPE' ) THEN
            IF (EQCUT(0) .NE. 0 ) THEN
C              --- CALCUL DES ARETES COUPEES
               IF ( .NOT. TRCCUT ) THEN
                  TRCCUT = .TRUE.
                  NBA = M(IAGEO2+2)
                  N = 3*( NBA + 1 )
                  CALL READRE(1,'LACU',IALACU,NBA+1,M,ISORT)
                  CALL READRE(2,'CUTA',IACUTA,N,M,ISORT)
                  NBP1 = NBA+1
                  CALL CUTCAR(M(IAGEO5),M(IAGEO6),M(1),EQCUT,NBP1,3,
     +                        NAC,M(IALACU),M(IACUTA))
                  IF ( NAC .LT. 3 ) THEN
                     WRITE ( IMP , 40 )
                     EQCUT(0) = 0
                     CALL TUER('LACU',M)
                     CALL TUER('CUTA',M)
                     TRCCUT = .FALSE.
                     RETURN
                  ENDIF
C
                  NACT = NAC*3 + 3
                  CALL READRE(2,'CUTA',IACUTA,NACT,M,ISORT)
               ENDIF
            ENDIF
C           --- DESSIN DE LA COUPE
            CALL EFFFEG(1)
            IPAS = 2
            CALL REFETR(M,M(IAGEO2),M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                  M(IAGEO6),M(IAGEO7),IPAS,1)
C
         ELSE IF ( ORDRE .EQ. 'CALCUL LA COUPE' ) THEN
            IF (EQCUT(0) .NE. 0 ) THEN
C              --- CALCUL DES ARETES COUPEES
               IF ( .NOT. TRCCUT ) THEN
                  CALL REFECO('> CALCUL DE LA COUPE')
                  TRCCUT = .TRUE.
                  NBA = M(IAGEO2+2)
                  N = 3*( NBA + 1 )
                  CALL READRE(1,'LACU',IALACU,NBA+1,M,ISORT)
                  CALL READRE(2,'CUTA',IACUTA,N,M,ISORT)
                  NBP1 = NBA+1
                  CALL CUTCAR(M(IAGEO5),M(IAGEO6),M(1),EQCUT,NBP1,3,
     +                        NAC,M(IALACU),M(IACUTA))
                  IF ( NAC .LT. 3 ) THEN
                     WRITE ( IMP , 40 )
                     EQCUT(0) = 0
                     CALL TUER('LACU',M)
                     CALL TUER('CUTA',M)
                     TRCCUT = .FALSE.
                     RETURN
                  ENDIF
C
                  NACT = NAC*3 + 3
                  CALL READRE(2,'CUTA',IACUTA,NACT,M,ISORT)
                  CALL REFECO(' ')
               ENDIF
            ENDIF
C =====================================================================
         ELSE IF ( ORDRE .EQ. 'AFFICHE COUPE AVEC CRITER' ) THEN
C
            ICRIT = 1
            CALL INIMSQ(1)
            CALL PUSH
            CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),PVUU(1),PVUU(2),PVUU(3),
     +      IVERTC)
            CALL PREPAR
            CALL MAICUT(M(IAGEO3),M(IAGEO4),M(IALACU),M(IACUTA),
     +      NBRVOL,.FALSE.,M(IAGEO5),M(IAGEO6),ICRIT,CRIQUA)
            CALL PULL
            RETURN
C
C
C ======================================================================
         ELSE IF ( ORDRE .EQ. 'INFO GENERALE' ) THEN
            WRITE(IMP,50)
            CALL IMNOP2(M(IANOP2))
            RETURN
C
C
C
C ======================================================================
         ELSE IF ( ORDRE .EQ. 'MET A JOUR TES COORDONNEES' ) THEN
            CALL TRTATA(M(IANOP4),M(IAGEO6),LNOP4)
            CALL TRGEMM(M,M,NUMBER,M(IAGEO2),M(IAGEO6),
     +                  0,0,M,M,M,IBID,IBID,0,0.)
C                       |<------------------>|
C                       TOUT CA C'EST DU BIDON !
            RETURN
C
C ======================================================================
         ELSE IF ( ORDRE .EQ. 'BOUGE LE POINT' ) THEN
            CALL INIMSQ(1)
            CALL BOUPOI(M(IAGEO4),M(IAGEO5),M(IAGEO6),M(IAPNFA))
            RETURN
C
         ELSE IF ( ORDRE .EQ. 'BOUGE LES X' ) THEN
            NBPOI = M(IAGEO2+1)
            CALL BOUCOO('X',IPNB,CRINF,M(IAGEO6),M(IAGEO7),NBPOI,NBPBOU)
            WRITE(TEXT,'(''NOMBRE DE POINTS CONCERNES:'',I6)') NBPBOU
            CALL REFECO(TEXT)
            RETURN
C
         ELSE IF ( ORDRE .EQ. 'BOUGE LES Y' ) THEN
            NBPOI = M(IAGEO2+1)
            CALL BOUCOO('Y',IPNB,CRINF,M(IAGEO6),M(IAGEO7),NBPOI,NBPBOU)
            WRITE(TEXT,'(''NOMBRE DE POINTS CONCERNES:'',I6)') NBPBOU
            CALL REFECO(TEXT)
            RETURN
C
         ELSE IF ( ORDRE .EQ. 'BOUGE LES Z' ) THEN
            NBPOI = M(IAGEO2+1)
            CALL BOUCOO('Z',IPNB,CRINF,M(IAGEO6),M(IAGEO7),NBPOI,NBPBOU)
            WRITE(TEXT,'(''NOMBRE DE POINTS CONCERNES:'',I6)') NBPBOU
            CALL REFECO(TEXT)
            RETURN
C
         ELSE
            WRITE(IMP,20) ORDRE,OBJET
            RETURN
C
         ENDIF
C
C ======================================================================
C     OBJET = LOUPE DE REFEXX
C ======================================================================
      ELSE IF ( OBJET .EQ. 'LOUPE DE REFEXX' ) THEN
C
         IF ( ORDRE(1:12) .EQ. 'AFFICHE ELEM' ) THEN
            IF ( ORDRE .EQ. 'AFFICHE ELEMENT NUM' ) THEN
               PRINT*,'> ELEMENT NUMERO: ',IPELEM
               IPELEM = IGEOEL(IPELEM,M(IAGEO3))
            ENDIF
C
            CALL COOREL(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),NCGE,
     +      NFACE,NBFACE,NARETE,NBARET,NPOINT,NBPOIN,EFRONT)
            CALL SIGVOL(NCGE,NPOINT,M(IAGEO6),ISIG)
            CALL COORPO(NBPOIN,NPOINT,M(IAGEO6),COOR)
            WRITE(IMP,70) IPELEM,(NPOINT(I),I=1,NBPOIN)
            WRITE(IMP,72)
            WRITE(IMP,74) ((COOR(I,J),I=1,3),J=1,NBPOIN)
            IF ( NCGE .EQ. 5 ) THEN
               DO 2 I = 1 , 3
                  V1(I) = COOR(I,2) - COOR(I,1)
                  V2(I) = COOR(I,3) - COOR(I,1)
                  V3(I) = COOR(I,4) - COOR(I,1)
    2          CONTINUE
               VOLUME = PRDMXT(V1,V2,V3) / 6.
            ENDIF
            GRAND = RINFO('GRAND')
            PETIT = -GRAND
            NUMBER = 2
            PILE(2) = 1
            XMIO(2) = GRAND
            XMAO(2) = PETIT
            YMIO(2) = GRAND
            YMAO(2) = PETIT
            ZMIO(2) = GRAND
            ZMAO(2) = PETIT
C
            DO 1 I = 1 , NBPOIN
               XMIO(2) = MIN(XMIO(2),COOR(1,I))
               XMAO(2) = MAX(XMAO(2),COOR(1,I))
               YMIO(2) = MIN(YMIO(2),COOR(2,I))
               YMAO(2) = MAX(YMAO(2),COOR(2,I))
               ZMIO(2) = MIN(ZMIO(2),COOR(3,I))
               ZMAO(2) = MAX(ZMAO(2),COOR(3,I))
    1       CONTINUE
C
            CUBLOU(1,1) = XMIO(NUMBER)
            CUBLOU(1,2) = YMIO(NUMBER)
            CUBLOU(1,3) = ZMIO(NUMBER)
            CUBLOU(2,1) = XMAO(NUMBER)
            CUBLOU(2,2) = YMAO(NUMBER)
            CUBLOU(2,3) = ZMAO(NUMBER)
            IMA = PILE(1)
            VISEE = ANGVI(1,IMA)
            ELEVA = ANGEL(1,IMA)
            ALFA  = ALPHA(1,IMA)/4.
            IVERT = IVERTI(1,IMA)
            CALL DEOBPV(CUBLOU,VISEE,ELEVA,ALFA,BET,IVERT)
            IMA = 1
            IOPTVU(NUMBER,1)=1
            CALL EFFFEG(3)
            CALL FENTR2(XMIF(5),XMAF(5),YMIF(5),YMAF(5)-0.7 )
            DXF = XMAF(5) - XMIF(5)
            DYF = YMAF(5) - YMIF(5) - 0.7
            IF ( DXF .LE. 0 .OR. DYF .LE. 0 ) THEN
               CALL BIP(1)
               CALL REFECO('> LOUPE TROP PETITE')
               RETURN
            ENDIF
C
            IF ( DYF .LT. 3. ) THEN
               WRITE(IMP,60)
            ENDIF
            IF ( DXF .LE. DYF ) THEN
               BET = ATAN( ( DYF / DXF ) * TAN( ALFA ) )
            ELSE
               BET = ALFA
               ALFA = ATAN( ( DXF / DYF ) * TAN( BET ) )
            END IF
            CALL THICK(0.01)
            OBSLOU(1) = OBS(NUMBER,IMA,1)
            OBSLOU(2) = OBS(NUMBER,IMA,2)
            OBSLOU(3) = OBS(NUMBER,IMA,3)
            PVULOU(1) = PVU(NUMBER,IMA,1)
            PVULOU(2) = PVU(NUMBER,IMA,2)
            PVULOU(3) = PVU(NUMBER,IMA,3)
            CALL CLIP(.TRUE.)
            CALL CLIP3(.TRUE.,.TRUE.)
            CALL PRSPCT(ALFA,BET)
            CALL INQMSQ(X1,X2,Y1,Y2)
            CALL DFMGRA(3,X1,X2,Y1,Y2)
            CALL NOPERS(.FALSE.)
C
            CALL PUSH
C           === POSITIONNEMENT DE L'OBSERVATEUR / OBJET ===
            CALL NRMLST(OBSLOU(1),OBSLOU(2),OBSLOU(3),
     +      PVULOU(1),PVULOU(2),PVULOU(3),IVERTC)
            CALL PREPAR
C
            IC = COULRF(-1)
            CALL LIGH3(0,0,IC)
            CALL DRAW3(0)
            CALL TRELEM(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),M(IAGEO6))
            CALL INIMSQ(3)
            TEXT = ' '
            TEXT(1:10) = '> VOLUME ='
            IF ( NCGE .EQ. 5 ) THEN
               WRITE(TEXT(11:19),'(G9.3)') VOLUME
            ELSE
               TEXT(12:18) = CSIGNE(ISIG)
C                          = 'POSITIF','NEGATIF'
            ENDIF
            CALL FENTXG(3,0.2)
            CALL INITXG(3)
            CALL LOCATE(3,1,1)
            CALL PRTEXT(3,TEXT)
            IF ( NCGE .EQ. 5 ) THEN
               CALL LOCATE(3,1,2)
               TEXT = ' '
               TEXT(1:10) = '> QUALITE='
               CRITER = CRIQUA(NCGE,COOR)
               IF ( CRITER .LE. 0.001 ) THEN
                  CRIT = 1000.
               ELSE
                  CRIT = 1./CRITER
               ENDIF
               WRITE(TEXT(11:16),'(F6.1)') CRIT
               CALL PRTEXT(3,TEXT)
            ENDIF
            NUMBER = 1
            CALL PULL
C           === DESSIN DANS LA FENETRE PRINCIPALE ===============
            DXF = XMAF(1) - XMIF(1)
            DYF = YMAF(1) - YMIF(1)
            IMA = PILE(NUMBER)
            ALFA = ALPHA(NUMBER,IMA)
            IF ( DXF .LE. DYF ) THEN
               BET = ATAN( ( DYF / DXF ) * TAN( ALFA ) )
            ELSE
               BET = ALFA
               ALFA = ATAN( ( DXF / DYF ) * TAN( BET ) )
            END IF
            CALL FENTR2(XMIF(1),XMAF(1),YMIF(1),YMAF(1))
            CALL THICK(0.01)
            CALL CLIP(.TRUE.)
            CALL CLIP3(.TRUE.,.TRUE.)
            CALL PRSPCT(ALFA,BET)
            D1 = DMIN(NUMBER,IMA)
            D2 = DMAX(NUMBER,IMA)
            CALL MASQU3(D1,D2)
            CALL PUSH
C           === POSITIONNEMENT DE L'OBSERVATEUR / OBJET ===
            CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),
     +      PVUU(1),PVUU(2),PVUU(3),IVERTC)
            CALL PREPAR
C
            DO 22 I = 1 , 10
               CALL LIGH3(0,0,MOD(I,2))
               CALL TRELEM(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                     M(IAGEO6))
               CALL WAITS(0.1)
   22       CONTINUE
C
            IF ( NCOLOR .GT. 2 ) THEN
               IC = COULRF(0)
               CALL LIGH3(0,0,IC)
               CALL DRAW3(0)
            ELSE
               IC = COULRF(-1)
               CALL LIGH3(0,0,IC)
               CALL DRAW3(1)
            ENDIF
            CALL TRELEM(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),M(IAGEO6))
C
            IC = COULRF(-1)
            CALL LIGH3(0,0,IC)
            CALL DRAW3(0)
            CALL PULL
            RETURN
C
C ==========================
         ELSE IF ( ORDRE .EQ. 'AFFICHE POINT NUMERO' ) THEN
            NBPNT = M(IAGEO2+1)
            IF ( IPNB .GT. NBPNT ) THEN
               WRITE(BUF7,'(I7)') NBPNT
               CALL REFECO('>ERREUR: NOMBRE MAXI DE POINTS='//BUF7)
               RETURN
            ENDIF
C
            IX = M(IAGEO6+(IPNB-1)*3+0)
            IY = M(IAGEO6+(IPNB-1)*3+1)
            IZ = M(IAGEO6+(IPNB-1)*3+2)
C
            CALL DRW3TX(0.5,1.,0)
            IF ( REMPLI ) THEN
               ICOL = 0
            ELSE
               ICOL = 1
            ENDIF
C
            DXF = XMAF(1) - XMIF(1)
            DYF = YMAF(1) - YMIF(1)
            IMA = PILE(NUMBER)
            ALFA = ALPHA(NUMBER,IMA)
            IF ( DXF .LE. DYF ) THEN
               BET = ATAN( ( DYF / DXF ) * TAN( ALFA ) )
            ELSE
               BET = ALFA
               ALFA = ATAN( ( DXF / DYF ) * TAN( BET ) )
            END IF
            CALL FENTR2(XMIF(1),XMAF(1),YMIF(1),YMAF(1))
            CALL THICK(0.01)
            CALL CLIP(.TRUE.)
            CALL CLIP3(.TRUE.,.TRUE.)
            CALL PRSPCT(ALFA,BET)
            CALL PUSH
C           === POSITIONNEMENT DE L'OBSERVATEUR / OBJET ===
            CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),
     +      PVUU(1),PVUU(2),PVUU(3),IVERTC)
            CALL PREPAR
C
            DO 21 I = 1 , 10
               CALL LIGH3(0,0,MOD(I,2))
               CALL TXT3D('*',1,IX,IY,IZ)
               CALL WAITS(0.1)
   21       CONTINUE
C
            CALL LIGH3(0,0,ICOL)
            CALL TXT3D('*',1,IX,IY,IZ)
C
            CALL PULL
            RETURN
C
C ==========================
         ELSE IF ( ORDRE .EQ. 'ANIME LA LOUPE' ) THEN
            CALL COOREL(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),NCGE,
     +      NFACE,NBFACE,NARETE,NBARET,NPOINT,NBPOIN,EFRONT)
C
            DO 3 I = 1 , NBARET
               NPOINT(1) = ABS(M(IAGEO5 + 3*(NARETE(I)-1)))
               NPOINT(2) = ABS(M(IAGEO5 + 3*(NARETE(I)-1)+ 1))
               CALL COORPO(2,NPOINT,M(IAGEO6),COOR(1,2*(I-1)+1))
    3       CONTINUE
C
            ICONN = COULRF(-1)
C
            DIST = DIST2P(OBSLOU,PVULOU)
C
            CALL FENTR2(XMIF(5),XMAF(5),YMIF(5),YMAF(5)-0.7 )
            DXF = XMAF(5) - XMIF(5)
            DYF = YMAF(5) - YMIF(5) - 0.7
            ALFA = ALPHA(2,1)
            IF ( DXF .LE. 0 .OR. DYF .LE. 0 ) THEN
               CALL BIP(1)
               CALL REFECO('> LOUPE TROP PETITE')
               RETURN
            ENDIF
C
            IF ( DXF .LE. DYF ) THEN
               BET = ATAN( ( DYF / DXF ) * TAN( ALFA ) )
            ELSE
               BET = ALFA
               ALFA = ATAN( ( DXF / DYF ) * TAN( BET ) )
            END IF
            CALL PRSPCT(ALFA,BET)
            CALL CLIP(.FALSE.)
            CALL CLIP3(.FALSE.,.FALSE.)
            CALL INQMSQ(XMSQ(1),XMSQ(2),YMSQ(1),YMSQ(3))
            XMSQ(1) = XMSQ(1) + (XMSQ(2)-XMSQ(1))/150.
            XMSQ(2) = XMSQ(2) - (XMSQ(2)-XMSQ(1))/200.
            XMSQ(3) = XMSQ(2)
            XMSQ(4) = XMSQ(1)
            YMSQ(1) = YMSQ(1) + (YMSQ(3)-YMSQ(1))/200.
C            YMSQ(3) = YMSQ(3) - (YMSQ(3)-YMSQ(1))/200.
            YMSQ(2) = YMSQ(1)
            YMSQ(4) = YMSQ(3)
C
            IC = COULRF(-1)
            CALL LIGH3(0,0,IC)
            CALL DRAW3(0)
            STEP = PI / SPEED
            DO 4 TETA = 0. , 4.*PI , STEP
               PHI = TETA/4. - PI/2.
               NEWOBS(1) = PVULOU(1) + DIST*COS(PHI)*COS(TETA)
               NEWOBS(2) = PVULOU(2) + DIST*COS(PHI)*SIN(TETA)
               NEWOBS(3) = PVULOU(3) + DIST*SIN(PHI)
C
               CALL PUSH
               CALL NRMLST(NEWOBS(1),NEWOBS(2),NEWOBS(3),
     +                     PVULOU(1),PVULOU(2),PVULOU(3),IVERTC)
               CALL PREPAR
               CALL POLY2F(XMSQ,YMSQ,4,0,0,0)
               CALL LIGH3(0,0,ICONN)
               DO 5 I = 1 , NBARET
                  IA = 2*I - 1
                  CALL MOV3TO(COOR(1,IA),COOR(2,IA),COOR(3,IA))
                  CALL LIN3TO(COOR(1,IA+1),COOR(2,IA+1),COOR(3,IA+1))
    5          CONTINUE
               CALL PULL
    4       CONTINUE
C
            CALL PUSH
C           === POSITIONNEMENT DE L'OBSERVATEUR / OBJET ===
            CALL NRMLST(OBSLOU(1),OBSLOU(2),OBSLOU(3),
     +      PVULOU(1),PVULOU(2),PVULOU(3),IVERTC)
            CALL PREPAR
            CALL POLY2F(XMSQ,YMSQ,4,0,0,0)
C
            IC = COULRF(-1)
            CALL LIGH3(0,0,IC)
            CALL DRAW3(0)
            CALL TRELEM(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),M(IAGEO6))
            CALL PULL
            CALL INIMSQ(3)
            CALL LIMITS(0)
            CALL INIMSQ(1)
C =================
         ELSE IF ( ORDRE .EQ. 'DESSINE LES ELEMENTS NEGATIFS' ) THEN
            CALL FENTR2(XMIF(1),XMAF(1),YMIF(1),YMAF(1))
            DXF = XMAF(1) - XMIF(1)
            DYF = YMAF(1) - YMIF(1)
            IMA = PILE(NUMBER)
            ALFA = ALPHA(NUMBER,IMA)
            IF ( DXF .LE. DYF ) THEN
               BET = ATAN( ( DYF / DXF ) * TAN( ALFA ) )
            ELSE
               BET = ALFA
               ALFA = ATAN( ( DXF / DYF ) * TAN( BET ) )
            END IF
            CALL THICK(0.01)
            CALL CLIP(.TRUE.)
            CALL CLIP3(.TRUE.,.TRUE.)
            CALL PRSPCT(ALFA,BET)
            D1 = DMIN(NUMBER,IMA)
            D2 = DMAX(NUMBER,IMA)
            CALL MASQU3(D1,D2)
C
            IF ( EQCUT(0) .NE. 0 ) THEN
C              === IL Y A UNE COUPE
               SGN    = EQCUT(1)*OBSS(1) + EQCUT(2)*OBSS(2) +
     +                  EQCUT(3)*OBSS(3) + EQCUT(4)
               SGNOBS = ISGNR(SGN)
               IF ( SGNOBS .EQ. 0 ) SGNOBS = 1
               CUT = .TRUE.
            ELSE
               CUT = .FALSE.
            ENDIF
C
            CALL PUSH
            CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),PVUU(1),PVUU(2),PVUU(3),
     &                  IVERTC)
            CALL PREPAR
            IPELEM = 1
            NBNEG = 0
            IF ( NCOLOR .GT. 2 ) THEN
               IC = COULRF(0)
               CALL LIGH3(0,0,IC)
               CALL DRAW3(0)
            ELSE
               IC = COULRF(-1)
               CALL LIGH3(0,0,IC)
               CALL DRAW3(1)
             ENDIF
C
            DO 11 I = 1 , NBRVOL
               CALL COOREL(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),NCGE,
     +         NFACE,NBFACE,NARETE,NBARET,NPOINT,NBPOIN,EFRONT)
C
               IF ( CUT ) THEN
                  CALL COORPO(NBPOIN,NPOINT,M(IAGEO6),COOR)
                  DO 14 J = 1 , 3
                     DO 14 K = 1 , NBPOIN
                        CGEL(J)=COOR(J,K)
   14             CONTINUE
                  SGN  = EQCUT(1)*CGEL(1) + EQCUT(2)*CGEL(2) +
     +                   EQCUT(3)*CGEL(3) + EQCUT(4)
                  ISGN = ISGNR(SGN)
                  IF ( ISGN .EQ. 0 ) ISGN = -SGNOBS
                  IF ( ISGN .EQ. SGNOBS ) GOTO 11
C                                         === MAUVAIS COTE ===
               ENDIF
               CALL SIGVOL(NCGE,NPOINT,M(IAGEO6),ISIG)
               IF ( ISIG .EQ. 1 ) THEN
C                 === ELEMENT NEGATIF ===
                  CALL TRELEM(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                        M(IAGEO6))
                  PRINT*,'> ELEMENT NEGATIF NUMERO : ',I
                  NBNEG = NBNEG + 1
               ENDIF
               IPELEM = IPELEM+NBFACE+2
   11       CONTINUE
C
            PRINT*,'>> AU TOTAL ',NBNEG,' ELEMENTS NEGATIFS'
            IC = COULRF(-1)
            CALL LIGH3(0,0,IC)
            CALL DRAW3(0)
            CALL PULL
C ==============
         ELSE IF ( ORDRE .EQ. 'DESSINE LES ELEMENTS MAUVAIS' ) THEN
            CALL FENTR2(XMIF(1),XMAF(1),YMIF(1),YMAF(1))
            DXF = XMAF(1) - XMIF(1)
            DYF = YMAF(1) - YMIF(1)
            IMA = PILE(NUMBER)
            ALFA = ALPHA(NUMBER,IMA)
            IF ( DXF .LE. DYF ) THEN
               BET = ATAN( ( DYF / DXF ) * TAN( ALFA ) )
            ELSE
               BET = ALFA
               ALFA = ATAN( ( DXF / DYF ) * TAN( BET ) )
            END IF
            CALL THICK(0.01)
            CALL CLIP(.TRUE.)
            CALL CLIP3(.TRUE.,.TRUE.)
            CALL PRSPCT(ALFA,BET)
            D1 = DMIN(NUMBER,IMA)
            D2 = DMAX(NUMBER,IMA)
            CALL MASQU3(D1,D2)
C
            IF ( EQCUT(0) .NE. 0 ) THEN
C              === IL Y A UNE COUPE
               SGN    = EQCUT(1)*OBSS(1) + EQCUT(2)*OBSS(2) +
     +                  EQCUT(3)*OBSS(3) + EQCUT(4)
               SGNOBS = ISGNR(SGN)
               IF ( SGNOBS .EQ. 0 ) SGNOBS = 1
               CUT = .TRUE.
            ELSE
               CUT = .FALSE.
            ENDIF
C
            CALL PUSH
            CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),PVUU(1),PVUU(2),PVUU(3),
     &                  IVERTC)
            CALL PREPAR
            IPELEM = 1
            NBNEG = 0
            IF ( NCOLOR .GT. 2 ) THEN
               IC = COULRF(0)
               CALL LIGH3(0,0,IC)
               CALL DRAW3(0)
            ELSE
               IC = COULRF(-1)
               CALL LIGH3(0,0,IC)
               CALL DRAW3(1)
            ENDIF
C
            DO 12 I = 1 , NBRVOL
               CALL COOREL(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),NCGE,
     +         NFACE,NBFACE,NARETE,NBARET,NPOINT,NBPOIN,EFRONT)
C
               CALL COORPO(NBPOIN,NPOINT,M(IAGEO6),COOR)
C
               IF ( CUT ) THEN
                  DO 13 J = 1 , 3
                     DO 13 K = 1 , NBPOIN
                        CGEL(J)=COOR(J,K)
   13             CONTINUE
                  SGN  = EQCUT(1)*CGEL(1) + EQCUT(2)*CGEL(2) +
     +                   EQCUT(3)*CGEL(3) + EQCUT(4)
                  ISGN = ISGNR(SGN)
                  IF ( ISGN .EQ. 0 ) ISGN = -SGNOBS
                  IF ( ISGN .EQ. SGNOBS ) GOTO 12
C                                         === MAUVAIS COTE ===
               ENDIF
C
               IF ( NCGE .EQ. 5 ) THEN
                  CRITER = CRIQUA(NCGE,COOR)
                  IF ( CRITER .LE. 0. ) THEN
                     PRINT*,'ELEMENT NEGATIF OU NUL: ', I
                     IVNUL = 1
                  ELSE
                     IVNUL = 0
                     CRIT = 1./CRITER
                  ENDIF
               ELSE
C                 === CRITER INCONNU ===
                  CRIT = 0
               ENDIF
C
               IF ( CRIT .GE. CRINF .OR. IVNUL .EQ. 1  ) THEN
C                 === ELEMENT MAUVAIS ===
                  CALL TRELEM(IPELEM,M(IAGEO3),M(IAGEO4),M(IAGEO5),
     +                        M(IAGEO6))
   15             FORMAT('> ELEMNT NUMERO ',I10,'  QUALITE ',F15.5)
                  IF ( IVNUL .EQ. 0 )  PRINT 15, I,CRIT
                  NBNEG = NBNEG + 1
               ENDIF
               IPELEM = IPELEM+NBFACE+2
   12       CONTINUE
C
            PRINT*,'>> AU TOTAL ',NBNEG,' ELEMENTS DE QUALITE SUP A ',
     +      CRINF
            IC = COULRF(-1)
            CALL LIGH3(0,0,IC)
            CALL DRAW3(0)
            CALL PULL
C
C
C ====
         ELSE
            WRITE(IMP,20) ORDRE,OBJET
            RETURN
C
         ENDIF
C
      ELSE
         WRITE(IMP,10) OBJET
C
C
      ENDIF
C
C
C
      END
