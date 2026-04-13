      SUBROUTINE TRMC3W(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRMC3G ( DESSIN DE MAILLAGE 3D )
C  ---      DEFORME , ISOVALEURS , VITESSES ...
C        POUR APOLLO , TEKTRO , BENSON OU AUTRE ( UTILISE F3D )
C  IN :
C  ---
C  M,XM,DM : LE SUPER TABLEAU
C  IPAS    : 1 : PREMIER APPEL
C            2 : NOUVEL APPEL AVEC UNE SD DIFFERENTE
C            4 : FIN ET SAUVEGARDE EVENTUELLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS : PL. GEORGE  E. SALTEL  A.GOLGOLAB B.MULLER  INRIA  1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NCOUP = 7)
      CHARACTER*72 FICMAC(2),NOMMAI(10),FICB,NOMB(10),NOMCOO(10),NOMSD
     +             ,NMECOU(NCOUP)*3,MNEMON*4,KINFO*80,CTITRE*72
      CHARACTER*4 OUINON,TYPESD,IMPRES(11,2)*37,NUMALP*1
      LOGICAL ITEST,ICMG,IB,EXIST,EXISTM,CONANC,LCUT,SOFTCO
     +        ,EXISTD,MIXT,REMPLI,TRACFL,LVIDE
      INTEGER PILE,SPECTR,COLIMP(0:10),STEREO
      DIMENSION NOPTRA(8),NOPXXX(8),NZCOOR(19),NZMAIL(67),NZB(16),
     +          NFB(10),NIMAIL(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10),VALIMP(10),ISELFA(11)
      DIMENSION M(*),XM(*),VALEUR(200),INDIC(200)
      DOUBLE PRECISION DM(*)
      COMMON /TRAVA1/ IFIL(29),IMPRE,IMPLEC,INILEC,IFI
C     ******  UTILITAIRES :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING
C     ******   OBJET :
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XFIL(60)
C     ******   FENETRES :
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C     ******   MASQUES :
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
C     ******   ZOOMS :
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C     ******  TAILLE DU DESSIN :
      COMMON/ COMTRT /IETAI,XMIT,XMAT,YMIT,YMAT
C     ******  PILE DES NUMERO , NIVEAU ET FICHIER B :
      COMMON/ CTRQNO /NUMNO,NUMB,NIMAIL,NFCOOR,NICOOR,NFB,NIB,NOPXXX,
     +                NFICBE
C     ******  PILE DES NOMS DES MAIL COOR ET DE B :
      COMMON/ CTRQSD /NOMMAI,NOMB,NOMCOO
C     ******  CONDITIONS D'OBSERVATIONS 3D :
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C     ******  ZOOM 3D :
      COMMON/ COMTGZ /IEZOM1,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
C     ******  CHAMPS ( ISOVALEURS ... ) :
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
C     ******  ADRESSES DES TABLEAUX DEJA CONSTRUITS
      COMMON/ COMVI1 / INAF1,INAFI,IAMAIL,IALITY,IALIPO,IACNB,IALACU,
     + IACUTA,NAC,INAFF,IOPPRE,IACONO
C     ****** TABLEAUX CONSTRUITS OU PAS - PASSAGE POUR SOFTCOPIE
C            LVIDE = PLACE VIDE POUR D'AUTRES VARIABLES LOGIQUES
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)
C     ****** CRITERE DE COPLANERITE
      COMMON/ COMEPS / EPS  
C
      DATA NMECOU /'VC ','DX ','DY ','GR ','ADX','ADY','AGR'/

 1000 FORMAT(' %% ERREUR TRMACW : 10 S.D. MAXI    ')                    #F
C1000 FORMAT(' %% ERROR TRMACW : 10 D.S. AT MOST  ')                    #GB
 2000 FORMAT('  %% ERREUR TRMC3W : MAUVAIS NOM DE FICHIER OU ',         #F
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)                        #F
C2000 FORMAT('  %% ERROR TRMC3W : WRONG FILE NAME OR ',                 #GB
C    +       'FILE ',I2,' ALREADY CONNECTED : ',A)                      #GB
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1080 FORMAT(1X,A,' : '/A/A/A)
 1100 FORMAT('  -- CAS DE CHARGE A DESSINER ( ENTRE 1 ET ',I3,' ) ? ')
 1101 FORMAT('  -- LOAD CASE TO PLOT ( FROM 1 TO ',I3,' )         ? ')
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
 2010 FORMAT(1X,A/A/A/A/A/A)
 3140 FORMAT(A37,A)
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6002 FORMAT(A,I8)
 6006 FORMAT(A,A/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
 6008 FORMAT(A,3(G15.7)/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
 6010 FORMAT(' -- TRACE : 0 ,  ETAT ACTUEL : VOIR , FINIR : FIN ',/
     +       ' --         OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- PLOT  : 0 , CURRENT STATUS : VIEW ,    END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?')
 6012 FORMAT(A,8(I2,3X))
 6013 FORMAT(A18,I4,A18,I4)
 6020 FORMAT(A,I2)
 6030 FORMAT(' WARNING : POUR LE PLAN ISOVALEUR SEUL LE ',
     + 'CHOIX 1 EST POSSIBLE .')
 6031 FORMAT(' WARNING : FOR THE ISOVALUE PLANE ONLY ',
     + 'CHOICE 1 IS POSSIBLE .')
 6032 FORMAT('  ** ERREUR TRMC3W: LE CAS 2D EST TRAITE PAR TRMCXX')
 6033 FORMAT('  ** ERROR TRMC3W: THE 2D CASE IS TREATED BY TRMCXX')
 6042 FORMAT(' -- POUR UTILISER LA STEREOSCOPIE : ',/,
     +       '        VOUS DEVEZ ETRE EN MODE BORROW SUR UN TERMINAL ',
     +       'DISPOSANT DE PLUS DE 256 COULEURS ')
 6043 FORMAT(' -- TO USE THE STEREOSCOPY : ',/,
     +       '        YOU MUST BE IN BORROW MODE WITH 256 COLORS ')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      ISELFA(1) = 0
      NDES   = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      NFICBE = 0
      KFLAGM = 0
      KFLAGC = 0
      NFICC  = 1000
      ICMG=.TRUE.
      IB = .TRUE.
      EXIST = .FALSE.
      EXISTD = .FALSE.
      EXISTM = .FALSE.
      IALITY = 1
      IALIPO = 1
      IAMAIL = 1
      INAF1 = 1
      INAFI = 1
      INAFF = 1
      IOPPRE = 100
      EPS = 1.E-5
      NOPTRA(8) = 0
      REMPLI = .TRUE.
      TRACFL = .TRUE.
      LSTERE = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=2,8
         NOPTRA(I) = 0
    1 CONTINUE
      NOPTRA(1) = 1
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      LUXE   = 0
      IVERT  = 3
      DO 2 I=1,10
         NOMMAI(I) = ' '
         NOMCOO(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
C     ---   INITIALISATIONS POUR UN TRACE DE CHAMP DE DEFORME :
         RAPORT = 100.
         SHRINK = .8
         NDSMT  = 1
         NTAB4  = 1
C     ---   INITIALISATIONS POUR UN TRACE DE CHAMP DE VITESSES :
         FLECHE = 2.
         IFLEC  = 1
C     ---   INITIALISATIONS POUR UN TRACE D'ISOVALEURS :
         IELEM  = 1
         LINDIC = 1
         IEQUI  = 1
         NEQUI  = 20
         NDT    = 101
         SPECTR = 1
C     ---   TYPE DU TERMINAL ( PREMIER PASSAGE ) :
      ITERM = 0
      CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
      IETAI = 0
C
    3 CONTINUE
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IDEP   = 1
      IMOD   = 0
C     ----------------------------------------------------------------
C             -----------------------------------------------
C             ------  ETAT OU RECHERCHE DES S.D.     --------
C             -----------------------------------------------
C     ----------------------------------------------------------------
 5000 CONTINUE
      IF ( KFLAGM .NE. 0 .AND. KFLAGC .NE. 0 ) THEN
         IMA = PILE(NUMBER)
         IF ( IMA .EQ. 0 .AND. IMOD .EQ. 0 ) THEN
C           ---   PREMIER PASSAGE POUR CETTE S.D.   ---
            IMOD = 1
            IVERTI(NUMBER,1) = IVERT
            DMIN(NUMBER,1) = SQRT( RINFO('PETIT') ) * 2.
            DMAX(NUMBER,1) = SQRT( RINFO('GRAND') ) / 2.
          VISEE = 30.
          ELEVA = 30.
          OUVER = 10.
          IOPTVU(NUMBER,1) = 0
          PI = 3.1415926
          ANGVI(NUMBER,1) = PI * VISEE / 180.
          ANGEL(NUMBER,1) = PI * ELEVA / 180.
          ALPHA(NUMBER,1) = PI * OUVER / 180.
        END IF
C        ---   ETAT ACTUEL   ---
         NBRESD = MAX( NBRESD,NUMBER )
         WRITE (IMPRIM,6000)
         LONGM = MIN( LEN(FICMAC(1)) + 6 , 72 )
         LONGC = MIN( LEN(FICMAC(2)) + 6 , 72 )
         IMPRES(11,1) = ' | 10 | TYPE DU DESSIN            | '
         IMPRES(11,2) = ' | 10 | PLOT TYPE                 | '
         IMPRES(1,1) = 'MAILLAGE SEUL                       '
         IMPRES(1,2) = 'MESH ONLY                           '
         IMPRES(2,1) = 'MAILLAGE ET SA DEFORMEE             '
         IMPRES(2,2) = 'MESH AND DEFORMATION                '
         IMPRES(3,1) = 'MAILLAGE ET ISOVALEURS              '
         IMPRES(3,2) = 'MESH AND ISOVALUES                  '
         IMPRES(4,1) = 'MAILLAGE ET VITESSES                '
         IMPRES(4,2) = 'MESH AND VELOCITY                   '
         IMPRES(5,1) = 'MAILLAGE ET COUPES D''UNE S.D. B     '
         IMPRES(5,2) = 'MESH AND CUT OF A D.S. B            '
         IF ( ABS(NOPTRA(2)).GE.10 ) THEN
            ITRAC = ABS(NOPTRA(2))/10+1
         ELSE
            ITRAC = ABS(NOPTRA(2))+1
         ENDIF
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITRAC,ILANG+1)
         IMPRES(11,1) = ' | 11 | NUMERO DU PERIPHERIQUE    | '
         IMPRES(11,2) = ' | 11 | DEVICE NUMBER             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1) ,ITERM
         IMPRES(11,1) = ' | 12 | TITRE DU DESSIN           | '
         IMPRES(11,2) = ' | 12 | PLOT TITLE                | '
         CTITRE = KINFO('TITRE')
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1), CTITRE
         IMA  = PILE(NUMBER)
         IMA1 = MAX(MOD(IMA+MIN(IMOD,1),5),1)
         IMPRES(1,1) = 'LONGITUDE / OX  LATITUDE  OUVERTURE  '
         IMPRES(1,2) = 'LONGITUDE / OX  LATITUDE  APERTURE   '
         IMPRES(2,1) = 'POINT REGARDE   POINT OBSERVATEUR    '
         IMPRES(2,2) = 'VIEWED POINT   OBSERVATION POINT     '
         IMPRES(11,1) = ' | 15 | MODE D''OBSERVATION        | '
         IMPRES(11,2) = ' | 15 | OBSERVATION MODE          | '
         IF ( IOPTVU(NUMBER,IMA1) .EQ. 0 ) THEN
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
            VISEE = 180. * ANGVI(NUMBER,IMA1) / PI
            ELEVA = 180. * ANGEL(NUMBER,IMA1) / PI
            OUVER = 180. * ALPHA(NUMBER,IMA1) / PI
            IMPRES(11,1) = ' | 16 | LONGIT. LATIT.  OUVERTURE | '
            IMPRES(11,2) = ' | 16 | LONGIT. LATIT.  APERTURE  | '
            WRITE (IMPRIM,6008) IMPRES(11,ILANG+1),VISEE,ELEVA,OUVER
         ELSE
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(2,ILANG+1)
            IMPRES(11,1) = ' | 17 | POINT REGARDE             | '
            IMPRES(11,2) = ' | 17 | VIEWED POINT              | '
            WRITE (IMPRIM,6008) IMPRES(11,ILANG+1),
     +      PVU(NUMBER,IMA1,1),PVU(NUMBER,IMA1,2),PVU(NUMBER,IMA1,3)
            IMPRES(11,1) = ' | 18 | POINT D''OBSERVATION       | '
            IMPRES(11,2) = ' | 18 | OBSERVATION POINT          | '
            WRITE (IMPRIM,6008) IMPRES(11,ILANG+1),
     +      OBS(NUMBER,IMA1,1),OBS(NUMBER,IMA1,2),OBS(NUMBER,IMA1,3)
         END IF
         IMPRES(1,1) = ' NON                                '
         IMPRES(1,2) = ' NO                                 '
         IMPRES(2,1) = ' ATTENUEE                           '
         IMPRES(2,2) = ' LOW                                '
         IMPRES(3,1) = ' NORMALE                            '
         IMPRES(3,2) = ' NORMAL                             '
         IMPRES(4,1) = ' ACCENTUEE                          '
         IMPRES(4,2) = ' HIGH                               '
         IMPRES(11,1) = ' | 88 | STEREOSCOPIE              | '
         IMPRES(11,2) = ' | 88 | STEREO VISION             | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(LSTERE+1,ILANG+1)
         IMPRES(11,1) = ' | 20 | S.D. MAIL A DESSINER      | '
         IMPRES(11,2) = ' | 20 | D.S. MAIL TO PLOT         | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICMAC(1)(1:LONGM)
         IMPRES(11,1) = ' | 20 | S.D. COOR A DESSINER      | '
         IMPRES(11,2) = ' | 20 | D.S. COOR TO PLOT         | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICMAC(2)(1:LONGC)
         IF ( NOPTRA(2) .NE. 0 ) THEN
            LONGB = MIN( LEN(FICB) + 6 , 72 )
            IMPRES(11,1) = ' | 21 | S.D. B UTILISEE           | '
            IMPRES(11,2) = ' | 21 | S.D. B USED               | '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICB(1:LONGB)
            IMPRES(11,1) = ' | 24 | CAS DE CHARGE             | '
            IMPRES(11,2) = ' | 24 | LOAD CASE                 | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NDSMT
            IMPRES(11,1) = ' | 27 | TABLEAU B4 SELECTIONNE    | '
            IMPRES(11,2) = ' | 27 | TABLE B4 SELECTED         | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NTAB4
         END IF
         IF ( ABS(NOPTRA(2)/10) .EQ. 1 ) THEN
            IMPRES(11,1) = ' | 22 | RAPPORT DE DEFORMATION    | '
            IMPRES(11,2) = ' | 22 | DEFORMATION RATIO         | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),RAPORT
         ELSE IF ( (NOPTRA(2)/10) .EQ. 2 ) THEN
            IMPRES(11,1) = ' | 32 | INCONNUE CHOISIE          | '
            IMPRES(10,1) = ' | 32 | MNEMONIQUE CHOISI         | '
            IMPRES(11,2) = ' | 32 | UNKNOWN CHOSEN            | '
            IMPRES(10,2) = ' | 32 | MNEMONIQUE CHOSEN         | '
            NDT1 = NDT /100
            NDT2 = NDT - 100*NDT1
            INTER = MNEMO(NDT2,MNEMON,0)
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NDT1
            WRITE (IMPRIM,6006) IMPRES(10,ILANG+1),MNEMON
            IMPRES(11,1) = ' | 25 | NOMBRE D''ISOVALEURS       | '
            IMPRES(11,2) = ' | 25 | NUMBER OF ISOVALUES       | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NEQUI
            IMPRES(11,1) = ' | 26 | CHOIX DES ISOVALEURS      | '
            IMPRES(11,2) = ' | 26 | CHOICE FOR ISOVALUES      | '
            IMPRES(1,1) = ' MIN < ** < MAX                     '
            IMPRES(1,2) = ' MIN < ** < MAX                     '
            IMPRES(2,1) = ' DE VALEURS DONNEES                 '
            IMPRES(2,2) = ' OF GIVEN VALUES                    '
            IMPRES(3,1) = ' ENTRE 2 VALEURS                    '
            IMPRES(3,2) = ' BETWEEN 2 VALUES                   '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IEQUI,ILANG+1)
            IMPRES(11,1) = ' | 72 | DESSIN DES ISOVALEURS     | '
            IMPRES(11,2) = ' | 72 | ISOVALUES PLOT            | '
            IMPRES(1,1) = ' AU TRAIT (COULEUR FIXE)            '
            IMPRES(1,2) = ' LINE (FIXED COLOUR)                '
            IMPRES(2,1) = ' AU TRAIT COULEUR                   '
            IMPRES(2,2) = ' COLOUR LINE                        '
            IMPRES(3,1) = ' REMPLISSAGE                        '
            IMPRES(3,2) = ' COLOURED-IN                        '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +            IMPRES(NOPTRA(8)+2,ILANG+1)
            IMPRES(11,1) = ' | 35 | REPRESENTATION DES ISOVAL.| '
            IMPRES(11,2) = ' | 35 | REPRESENTATION OF ISOVAL. | '
            IMPRES(1,1)  = ' SUR LA SURFACE                     '
            IMPRES(1,2)  = ' ON THE SURFACE                     '
            IMPRES(2,1)  = ' DANS LA MASSE                      '
            IMPRES(2,2)  = ' IN THE MASS                        '
            I = NOPTRA(2)-(NOPTRA(2)/10)*10+1
            WRITE (IMPRIM,6006 ) IMPRES(11,ILANG+1),IMPRES(I,ILANG+1)
            IMPRES(11,1) = ' | 45 | SPECTRE DE COULEURS       | '
            IMPRES(11,2) = ' | 45 | COLOUR SPECTRUM IN USE    | '
            IMPRES(1,1)  = ' CREATION                           '
            IMPRES(1,2)  = ' CREATION                           '
            IMPRES(2,1)  = ' STANDARD : ROUGE -> BLEU           '
            IMPRES(2,2)  = ' STANDARD : RED -> BLUE             '
            IMPRES(3,1)  = ' ARC EN CIEL : ROUGE -> VIOLET      '
            IMPRES(3,2)  = ' RAINBOW : RED -> VIOLET            '
            IMPRES(4,1)  = ' THERMIQUE                          '
            IMPRES(4,2)  = ' THERMAL                            '
            IMPRES(5,1)  = ' MAXIMUM : NOIR -> BLANC            '
            IMPRES(5,2)  = ' MAXIMUM : BLACK -> WHITE           '
            IMPRES(6,1)  = ' NOIR ET BLANC                      '
            IMPRES(6,2)  = ' BLACK & WHITE                      '
            I = ABS( SPECTR )+1
            WRITE (IMPRIM,6006 ) IMPRES(11,ILANG+1),IMPRES(I,ILANG+1)
            IMPRES(11,1) = ' | 46 | SENS DU SPECTRE           | '
            IMPRES(11,2) = ' | 46 | SPECTRUM DIRECTION        | '
            IMPRES(1,1)  = ' DIRECTE                            '
            IMPRES(1,2)  = ' DIRECT                             '
            IMPRES(2,1)  = ' INVERSE                            '
            IMPRES(2,2)  = ' INVERSE                            '
            IF ( SPECTR .GT. 0 ) THEN
               I = 1
            ELSE
               I = 2
            ENDIF
            WRITE (IMPRIM,6006 ) IMPRES(11,ILANG+1),IMPRES(I,ILANG+1)
            IMPRES(11,1) = ' | 34 | COULEUR-VALEUR IMPOSE     | '
            IMPRES(11,2) = ' | 34 | COLOR-VALUE IMPOSED       | '
            IMPRES(1,1)  = ' NON                                '
            IMPRES(1,2)  = ' NO                                 '
            IMPRES(2,1)  = ' OUI                                '
            IMPRES(2,2)  = ' YES                                '
            IF ( SPECTR .EQ. 0 ) THEN
               I = 1
            ELSE
               I = 2
            ENDIF
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(I,ILANG+1)
            IMPRES(11,1) = ' | 71 | MARQUAGE DES ISOVALEURS   | '
            IMPRES(11,2) = ' | 71 | ISOVALUES ARE POINTED     | '
            IMPRES(1,1)  = ' NON                                '
            IMPRES(1,2)  = ' NO                                 '
            IMPRES(2,1)  = ' OUI                                '
            IMPRES(2,2)  = ' YES                                '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                          IMPRES(NOPTRA(7)+1,ILANG+1)
         ELSE IF ( ABS(NOPTRA(2)) .EQ. 3 ) THEN
            IMPRES(11,1) = ' | 29 | FLECHE MAXI EN CM.        | '
            IMPRES(11,2) = ' | 29 | BIGEST ARROW IN CM.       | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),FLECHE
            IMPRES(11,1) = ' | 28 | EXTREMITE DES FLECHES     | '
            IMPRES(11,2) = ' | 28 | ARROW ENDS                | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),IFLEC
            IMPRES(11,1) = ' | 41 | TRANSPARENCE              | '
            IMPRES(11,2) = ' | 41 | TRANSPARENCY              | '
            IMPRES(1,1)  = ' NON                                '
            IMPRES(1,2)  = ' NO                                 '
            IMPRES(2,1)  = ' OUI                                '
            IMPRES(2,2)  = ' YES                                '
            IF ( NOPTRA(2) .GT. 0 ) THEN
               I=0
            ELSE
               I=1
            ENDIF
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                          IMPRES(I+1,ILANG+1)
            IMPRES(11,1) = ' | 36 | FLECHES TRACEES           | '
            IMPRES(11,2) = ' | 36 | ARROWS PLOTTED            | '
            IMPRES(1,1)  = ' NON                                '
            IMPRES(1,2)  = ' NO                                 '
            IMPRES(2,1)  = ' OUI                                '
            IMPRES(2,2)  = ' YES                                '
            IF ( TRACFL ) THEN
               I=1
            ELSE
               I=0
            ENDIF
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                          IMPRES(I+1,ILANG+1)
         ENDIF
         IMA = PILE(NUMBER)
         IMA1 = MAX(MOD(IMA+MIN(IMOD,1),5),1)
         IMPRES(11,1) = ' | 31 | QUESTIONS SUR UNE S.D.    | '
         IMPRES(11,2) = ' | 31 | QUESTIONS ABOUT A D.S.    | '
         IMPRES(1,1)  = ' NON                                '
         IMPRES(1,2)  = ' NO                                 '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         IMPRES(11,1) = ' | 30 | TAILLE DU DESSIN          | '
         IMPRES(11,2) = ' | 30 | PLOT SIZE                 | '
         IF ( IETAI .EQ. 0 ) THEN
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'AUTO'
         ELSE
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),TAILLE
         END IF
         IMPRES(11,1) = ' | 40 | TYPE DES CARACTERES       | '
         IMPRES(11,2) = ' | 40 | CHARACTER TYPE            | '
         IF ( LUXE .EQ. 0 ) THEN
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'HARD'
         ELSE
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'SOFT'
         END IF
         IMPRES(11,1) = ' | 50 | ITEMS TRACES              | '
         IMPRES(11,2) = ' | 50 | ITEMS TO PLOT             | '
         IMPRES(1,1) = 'PAS DE MAILLAGE                     '
         IMPRES(1,2) = 'NO MESH                             '
         IMPRES(2,1) = 'ARETES DE LA PEAU (TOUTES)          '
         IMPRES(2,2) = 'OUTER SURFACE EDGES (ALL)           '
         IMPRES(3,1) = 'ARETES DE LA PEAU (VISIBLES)        '
         IMPRES(3,2) = 'SURFACE EDGES (VISIBLE)             '
         IMPRES(4,1) = 'ARETES DE LA PEAU (CACHEES)         '
         IMPRES(4,2) = 'SURFACE EDGES (HIDDEN)              '
         IMPRES(5,1) = 'PEAU SHRINKEE (TOUTES FACES)        '
         IMPRES(5,2) = 'SHRINKED SURFACE (ALL FACES)        '
         IMPRES(6,1) = 'SHRINK DE LA PEAU (FACES VUES)      '
         IMPRES(6,2) = 'SHRINKED SURFACE (VISIBLE FACES)    '
         IMPRES(7,1) = 'SHRINK PEAU (FACES NON VUES)        '
         IMPRES(7,2) = 'SHRINKED SURFACE (HIDDEN FACES)     '
         IMPRES(8,1) = 'TOUS LES ELEMENTS                   '
         IMPRES(8,2) = 'ALL ELEMENTS                        '
         IMPRES(9,1) = 'ALL ELEMENTS (SHRINK)               '
         IMPRES(9,2) = 'ALL ELEMENTS (SHRINKED)             '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                       IMPRES(ABS(NOPTRA(1))+1,ILANG + 1 )
         IF ( ABS(NOPTRA(2)/10).EQ.1) THEN
           IMPRES(11,1) = ' | 50 | ITEMS TRACES ( DEFORMEE ) | '
           IMPRES(11,2) = ' | 50 | ITEMS TO PLOT (DEFORM)    | '
           NOPT = ABS(NOPTRA(2))-9
           WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                       IMPRES(ABS(NOPT),ILANG + 1 )
         ENDIF
         IOPTS = ABS(NOPTRA(1))
         IF ( IOPTS .EQ. 4 .OR. IOPTS .EQ. 5 .OR.
     +           IOPTS .EQ. 6 .OR. IOPTS .EQ. 8 ) THEN
           IMPRES(11,1) = ' | 23 | COEFFICIENT DE SHRINK     | '
           IMPRES(11,2) = ' | 23 | SHRINK RATIO              | '
           WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),SHRINK
         END IF
         IMPRES(11,1) = ' | 51 | ARETES COPLANAIRES        | '
         IMPRES(11,2) = ' | 51 | COPLANAR EDGES            | '
         IF ( NOPTRA(1) .LT. 0 ) THEN
            IMPRES(1,1) = 'TRACEES                             '
            IMPRES(1,2) = 'DISPLAYED                           '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         ELSE
            IMPRES(1,1) = 'ELIMINEES                           '
            IMPRES(1,2) = 'ELIMINATED                          '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         END IF
         NOPT = ABS(NOPTRA(2))
         IF ( NOPT.LT.10 .OR. NOPT.GE.20 ) GOTO 666
         IMPRES(11,1) = ' | 52 | ARETES COPLANAIRES (DEF.) | '
         IMPRES(11,2) = ' | 52 | COPLANAR EDGES (DEFORMED) | '
         IF ( NOPTRA(2) .LT. 0 ) THEN
            IMPRES(1,1) = 'TRACEES                             '
            IMPRES(1,2) = 'DISPLAYED                           '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         ELSE
            IMPRES(1,1) = 'ELIMINEES                           '
            IMPRES(1,2) = 'ELIMINATED                          '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         END IF
  666    CONTINUE
         IMPRES(11,1) = ' | 53 | CRITERE DE COPLANERITE    | '
         IMPRES(11,2) = ' | 53 | COPLANARITY CRITERIUM     | '
         WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),EPS
         IMPRES(10,1) = ' | 54 | REMPLISSAGE DES FACES     | '
         IMPRES(10,2) = ' | 54 | COLOUR-IN FACES           | '
         IF (REMPLI) THEN
          IMPRES(11,1) = ' FACES COLOREES                     '
          IMPRES(11,2) = ' COLOUR-IN FACES                    '
         ELSE
          IMPRES(11,1) = ' FACES COULEUR DU FOND              '
          IMPRES(11,2) = ' FACES WITHOUT COLOR                '
         ENDIF
         WRITE (IMPRIM,6006) IMPRES(10,ILANG+1),IMPRES(11,ILANG+1)
         IF (ABS(NOPTRA(1)) .EQ. 2 .OR. ABS(NOPTRA(1)) .EQ. 3 ) THEN
          IMPRES(11,1) = ' | 55 | SELECTION DES FACES       | '
          IMPRES(11,2) = ' | 55 | SELECTION OF THE FACES    | '
          IMPRES(1,1) = 'NON                                 '
          IMPRES(1,2) = 'NO                                  '
          IMPRES(2,1) = 'OUI                                 '
          IMPRES(2,2) = 'YES                                 '
          IREP1 = ISELFA(1)
          IF (ISELFA(1) .NE. 0 ) IREP1 = 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IREP1+1,ILANG+1)
         ENDIF
C
         IMPRES(11,1) = ' | 56 | ORIENTATION DES FACES     | '
         IMPRES(11,2) = ' | 56 | FACE ORIENTATION          | '
         IF ( .NOT. MIXT ) THEN
            IMPRES(1,1) = 'ORIENTEES                           '
            IMPRES(1,2) = 'ORIENTED                            '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         ELSE
            IMPRES(1,1) = 'NON ORIENTEES                       '
            IMPRES(1,2) = 'NOT ORIENTED                        '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         END IF
C
         IMPRES(11,1) = ' | 60 | LEGENDE                   | '
         IMPRES(11,2) = ' | 60 | LEGEND                    | '
         IMPRES(1,1) = 'NON                                 '
         IMPRES(1,2) = 'NO                                  '
         IMPRES(2,1) = 'OUI                                 '
         IMPRES(2,2) = 'YES                                 '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IELEG+1,ILANG+1)
         IMPRES(1,1) = 'AUCUN                               '
         IMPRES(1,2) = 'NONE                                '
         IMPRES(2,1) = 'ELEMENTS                            '
         IMPRES(2,2) = 'ELEMENTS                            '
         IMPRES(4,1) = 'NOEUDS                              '
         IMPRES(4,2) = 'NODES                               '
         IMPRES(5,1) = 'SOUS-DOMAINES                       '
         IMPRES(5,2) = 'SUB-DOMAINS                         '
         IMPRES(6,1) = 'TOUTES REFERENCES                   '
         IMPRES(6,2) = 'ALL REFERENCES                      '
         IMPRES(8,1) = 'REFERENCE DES NOEUDS                '
         IMPRES(8,2) = 'REFERENCE OF THE NODES              '
         IMPRES(9,1) = 'REFERENCE DES ARETES                '
         IMPRES(9,2) = 'REFERENCE OF THE EDGES              '
         IMPRES(10,1) = 'REFERENCE DES FACES                 '
         IMPRES(10,2) = 'REFERENCE OF THE FACES              '
         IMPRES(11,1) = ' | 70 | NUMERO                    | '
         IMPRES(11,2) = ' | 70 | NUMBER                    | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(3)+1,ILANG+1)
         IMPRES(1,1) = 'CONTINU                             '
         IMPRES(1,2) = 'SOLID                               '
         IMPRES(2,1) = 'POINTILLE                           '
         IMPRES(2,2) = 'DOTTED                              '
         IMPRES(3,1) = 'TIRETE                              '
         IMPRES(3,2) = 'DASHED                              '
         IMPRES(4,1) = 'MIXTE                               '
         IMPRES(4,2) = 'MIXED                               '
         IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (MAILLAGE)| '
         IMPRES(11,2) = ' | 80 | LINE TYPE (MESH)          | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(5)+1,ILANG+1)
         IF ( ABS(NOPTRA(2))/10 .EQ. 1 ) THEN
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (DEFORME) | '
            IMPRES(11,2) = ' | 80 | LINE TYPE (DEFORMATION)   | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         END IF
         IF ( ABS(NOPTRA(2))/10 .EQ. 2 ) THEN
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (ISOVAL.) | '
            IMPRES(11,2) = ' | 80 | LINE TYPE (ISOVALUES)     | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         END IF
         IF ( ABS(NOPTRA(2)) .EQ. 3 ) THEN
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (FLECHES) | '
            IMPRES(11,2) = ' | 80 | LINE TYPE (ARROWS)        | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         END IF
         WRITE (IMPRIM,6000)
      ELSE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. MAIL   ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. MAIL? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC(1))
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. COOR   ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. COOR? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC(2))
         KFLAGM = 0
         KFLAGC = 0
         GO TO 5003
      END IF
      GO TO 5004
C     ----------------------------------------------------------------
C     ------   VERIFIER SI LES S.D. EXISTENT DEJA   ------------------
C     ----------------------------------------------------------------
 5003 CONTINUE
      IMOD = 0
C      ITRAC = 1
      NOPTRA(2) = 0
      DO 14 I=1,NBRESD
         IF ( FICMAC(1) .EQ. NOMMAI(I) ) THEN
C           ---   FICHIER RETROUVE   ---
            KFLAGM = I
            NUMBER = I
            NIVMAI = NIMAIL(I)
            NFMAIL = 0
            IOSTA1 = 0
           GO TO 19
         ELSE
C           ---   FICHIER NOUVEAU    ---
            KFLAGM = 0
         END IF
   14 CONTINUE
   19 CONTINUE
      DO 18 I=1,NBRESD
         IF ( FICMAC(2) .EQ. NOMCOO(I) ) THEN
C           ---   FICHIER RETROUVE   ---
            KFLAGC = I
            NUMBER = I
            NIVCOO = NICOOR(I)
            NFCOO  = NFCOOR(I)
            IOSTA2 = 0
            IMOD = 0
            GO TO 20
         ELSE
C           ---   FICHIER NOUVEAU    ---
            KFLAGC = 0
         END IF
   18 CONTINUE
   20 CONTINUE
      IF ( KFLAGM .EQ. 0 ) THEN
C        ---   LE FICHIER EST NOUVEAU   ---
         CALL TRUNIT (NFMAIL)
         CALL OUVRIR(NFMAIL,FICMAC(1),'OLD,UNFORMATTED',0,IOSTA1)
         NUMBER = NBRESD + 1
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR TRMC3W : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRMC3W : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1),'MAIL'
            WRITE(IMPRIM,1000)
            CALL ARRET(1000) 
         END IF
         NOMMAI(NUMBER) = FICMAC(1)
      END IF
      IF ( KFLAGC .EQ. 0 ) THEN
         CALL TRUNIT (NFCOO)
         CALL OUVRIR(NFCOO,FICMAC(2),'OLD,UNFORMATTED',0,IOSTA2)
         NUMBER = NBRESD + 1
         NFCOOR(NUMBER) = NFCOO
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR TRMC3W : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRMC3W : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1),'COOR'
            WRITE(IMPRIM,1000)
            CALL ARRET(1000) 
         END IF
         NOMCOO(NUMBER) = FICMAC(2)
      END IF
      IF (IOSTA1.NE.0 .OR. IOSTA2.NE. 0 ) THEN
         CALL BIP(2)
         WRITE(IMPRIM,2000) NFMAIL,FICMAC(1)
         WRITE(IMPRIM,2000) NFCOO,FICMAC(2)
         CLOSE (NFMAIL)
         CLOSE (NFCOOR(NUMBER))
         NOMMAI(NUMBER) = ' '
         NOMCOO(NUMBER) = ' '
         NUMBER = NUMBER - 1
         GO TO 5000
      END IF
C        -- RECHERCHE D'UN NIVEAU LIBRE
      IF (KFLAGM .EQ. 0 ) THEN
       CALL NIVLIB(M,'MAIL',NIVMAI,1)
       NIMAIL(NUMBER) = NIVMAI
      ENDIF
      IMPRES(1,1) = '  ** LA S.D.                         '
      IMPRES(1,2) = '  ** THE D.S.                        '
      IMPRES(2,1) = ' , S.D. NUMERO :                     '
      IMPRES(2,2) = ' , D.S. NUMBER :                     '
      IMPRES(3,1) = ' EST RESTAUREE                       '
      IMPRES(3,2) = ' IS RESTORED                         '
      WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),'MAIL',
     +                      IMPRES(2,ILANG+1)(1:17),
     +                      NUMBER,IMPRES(3,ILANG+1)
      NOPTRA(2) = 0
      CALL SDREST(M,'MAIL',NFMAIL,NIVMAI,NZMAIL,67,NCMAIL,IAMAIL)
      IAN0 = M( IAMAIL + 2 )
      IAN2 = M( IAMAIL + 8 )
      NDIM = M( IAN2 )
      NINCFV = M(IAN2 + 1)
      DO 4 K=1,20
C     IFIL DE 1 A 20 REPRESENTE LE COMMON TRAVA1
         IFIL(K) = M( IAN0 + K - 1 )
    4 CONTINUE
      IF ( NDIM .EQ. 2 ) THEN
          IF (ILANG .EQ. 0) THEN
            WRITE(IMPRIM,6032)
          ELSE
            WRITE(IMPRIM,6033)
          ENDIF
          CALL ARRET(6014)
      END IF
C ----- EST-CE QU'IL Y A D'AUTRES ELEMENTS QUE DES ELEMENTS VOLUMIQUES
C       PRESENTS DANS LE MAILLAGE
      NTYELM = M(IAN2+2)
      IAMAIC = M(IAMAIL+38)
      MIXT = .FALSE.
      DO 13 I = 0 , NTYELM - 1
         IF ( M(IAMAIC+I).GE.1 .AND. M(IAMAIC+I).LE.4 ) MIXT = .TRUE.
   13 CONTINUE
      IF (KFLAGM .EQ. 0 ) CLOSE (NFMAIL)
      KFLAGM = NUMBER
C     -- RECHERCHE D'UN NIVEAU LIBRE
      IF (KFLAGC .EQ. 0) THEN
        CALL NIVLIB(M,'COOR',NIVCOO,1)
        NICOOR(NUMBER) = NIVCOO
      ENDIF
      WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),'COOR',
     +                      IMPRES(2,ILANG+1)(1:17),
     +                      NUMBER,IMPRES(3,ILANG+1)
      CALL SDREST(M,'COOR',NFCOO,NIVCOO,NZCOOR,16,NCCOOR,IACOOR)
      IAN2 = M( IACOOR + 8 )
      NDIM = M( IAN2+2 )
      IF ( NDIM .EQ. 2 ) THEN
          IF (ILANG .EQ. 0) THEN
            WRITE(IMPRIM,6032)
          ELSE
            WRITE(IMPRIM,6033)
          ENDIF
          CALL ARRET(6014)
      END IF
      KFLAGC = NUMBER
      GO TO 5000
C
C     ----------------------------------------------------------------
C     ------------      QUESTIONS      -------------------------------
C     ----------------------------------------------------------------
 5004 CONTINUE
C     -------------------   MODIFICATIONS DE L'ETAT OU TRACE   ---------
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,6011)
      ELSE
         WRITE (IMPRIM,6010)
      END IF
      CALL LIBMAJ(OUINON)
 5001 CONTINUE
      IF ( OUINON(1:1) .EQ. '0' ) THEN
         IF ( IMOD .EQ. 0 ) IDEP = 0
         IF ( PILE(NUMBER) .EQ. 0 ) IDEP = 1
         GO TO 45
      ELSE IF  ( OUINON(1:1) .EQ. 'S' .OR. OUINON(1:1) .EQ. 'V' ) THEN
         GOTO 5000
      ELSE IF  ( OUINON(1:1) .EQ. 'E' .OR. OUINON(1:1) .EQ. 'F' ) THEN
         IPAS= 4
         CALL ENDDEV(ABS(ITERM))
         GOTO 46
      END IF
      IMA  = PILE(NUMBER)
      IMAO = IMA
      IMA  = IMA + 1
      IF ( IMA .GT. 5 ) IMA = 1
      IF ( OUINON(1:2) .EQ. '10' ) THEN
         IMPRES(2,1) = ' MAILLAGE   : 0  --  DEFORME  : 1   '
         IMPRES(2,2) = ' MESH       : 0  --  DEFORMATION : 1   '
         IMPRES(3,1) = ' ISOVALEURS : 2  --  VITESSE  : 3   '
         IMPRES(3,2) = ' ISOVALUES  : 2  --  VELOCITY : 3 ? '
         IMPRES(1,1) = ' TYPE DE DESSIN '
         IMPRES(1,2) = ' PLOT TYPE      '
  104    WRITE (IMPRIM,1080) (IMPRES(I,ILANG+1),I=1,3)
         CALL LIBENT(NOPTRA(2))
         IMAO = MAX(IMAO,1)
         IOPTVU(NUMBER,IMA) = 0
         ANGVI(NUMBER,IMA) = ANGVI(NUMBER,IMAO)
         ANGEL(NUMBER,IMA) = ANGEL(NUMBER,IMAO)
         ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMAO)
         ITRAC = NOPTRA(2)
         IF (ITRAC .GT.3 .OR. ITRAC .LT. 0) THEN
            CALL BIP(1)
            GOTO 104
         ENDIF
         EXIST = .FALSE.
         EXISTD = .FALSE.
         EXISTM = .FALSE.
         IF ( ITRAC .NE. 0 ) THEN
            OUINON(1:2) = '21'
            IF ( ITRAC .EQ. 1 )   NOPTRA(2) = 11
            IF ( ITRAC .EQ. 2 )   NOPTRA(2) = 20
            GO TO 5001
         END IF
         IB = .TRUE.
         GO TO 5000
       ELSE IF ( OUINON(1:2) .EQ. '11' ) THEN
C    CHANGEMENT DE DEVICE
         CALL ENDDEV(-ABS(ITERM))
         ITERM = 0
         CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '12' ) THEN
C    CHANGEMENT DE TITRE
        IMPRES(11,1) = 'TITRE DU DESSIN ?'
        IMPRES(11,2) = 'TITLE OF THE JOB ?'
        WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(CTITRE)
        CALL TITRE(CTITRE)
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '20' ) THEN
         ICMG = .TRUE.
         IB = .TRUE.
         EXIST = .FALSE.
         EXISTD = .FALSE.
         EXISTM = .FALSE.
         DO 33 J=1,NBRESD
            IF ( ILANG.EQ.1 ) THEN         
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED :             ',
     +            NOMMAI(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMMAI(J)
            END IF
   33    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. MAIL   ? '
         IMPRES(11,2) = ' NAME OF THE FILE OF THE D.S. MAIL ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC(1))
C
         DO 34 J=1,NBRESD
            IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED :             ',
     +            NOMCOO(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMCOO(J)
            END IF
   34    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. COOR   ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. COOR ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC(2))
         GO TO 5003
      ELSE IF ( OUINON(1:2) .EQ. '30' ) THEN
C        ---   TAILLE DU DESSIN EN CM :
         IB = .TRUE.
         IF ( IETAI .EQ. 1 ) THEN
            IETAI = 0
         ELSE
            IMPRES(1,1) = ' TAILLE EN CM. OU 0.              ? '
            IMPRES(1,2) = ' SIZE IN CM. OR 0.                ? '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            CALL LIBRSP(TAILLE)
            IF ( TAILLE .EQ. 0. ) THEN
               IETAI = 0
            ELSE
               IETAI = 1
               XMIT  = 0.
               YMIT  = 0.
               XMAT  = XMIT + TAILLE
               YMAT  = YMIT + TAILLE
            END IF
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '40' ) THEN
          IF ( LUXE .EQ. 0 ) THEN
             LUXE = 1
          ELSE
             LUXE = 0
          END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '31' ) THEN
   35    IMPRES(1,1) = ' MAIL : 0 -- COOR : 1             ? '
         IMPRES(2,1) = ' MAIL : 0 -- COOR : 1 -- B : 2    ? '
         KK = 1
         IF ( ITRAC .GT. 0 ) KK = 2
         WRITE (IMPRIM,6001) IMPRES(KK,1)
         CALL LIBENT(ITYP)
         IF ( ITYP .EQ. 0 ) THEN
            TYPESD = 'MAIL'
            NIVEAU = NIMAIL(NUMBER)
            NOMSD  = NOMMAI(NUMBER)
            WRITE (OUINON,'(A2,A1,A1)') 'MA',NUMALP(NIVEAU),'%'
         ELSE IF ( ITYP .EQ. 1 ) THEN
            TYPESD = 'COOR'
            NIVEAU = NICOOR(NUMBER)
            NOMSD  = NOMCOO(NUMBER)
            WRITE (OUINON,'(A2,A1,A1)') 'CO',NUMALP(NIVEAU),'%'
         ELSE IF ( ITYP .EQ. 2 ) THEN
            TYPESD = 'B   '
            NIVEAU = NIB(NUMBER)
            NOMSD  = NOMB(NUMBER)
            WRITE (OUINON,'(A2,A1,A1)') 'B ',NUMALP(NIVEAU),'%'
         ELSE
            GO TO 35
         END IF
         CALL TROUVE(NTYP,OUINON,IADRES,L19,NUMC,M)
   15    CONTINUE
         IF ( ITYP .EQ. 0 ) THEN
            CALL CNVOIM(NOMSD,TYPESD,IOPT,NUMREC)
         ELSE IF ( ITYP .EQ. 1 ) THEN
            CALL CNVOIC(NOMSD,TYPESD,IOPT,NUMREC,XREC,YREC,ZREC)
         ELSE
            CALL CNVOIB(NOMSD,TYPESD,IOPT,NUMREC)
         END IF
         IF ( IOPT .EQ. 0 ) THEN
   16       CONTINUE
            IF ( ILANG.EQ.1 ) THEN
               CALL REPONT(ILANG,ITEST,' -- END JOB                   ')
            ELSE
               CALL REPONT(ILANG,ITEST,' -- FINIR                     ')
            END IF
            IF ( .NOT. ITEST ) GO TO 17
            IPAS = 4
            GO TO 46
         END IF
         NFIC0 = 0
         IF ( TYPESD .EQ. 'MAIL' ) THEN
             IAN2 = M( IADRES + 8  )
             IAN3 = M( IADRES + 11 )
             IANC = M( IADRES + 38 )
             IANI = M( IADRES + 56 )
             IANJ = M( IADRES + 59 )
             IANL = M( IADRES + 65 )
             CALL INFOMA(M,IOPT,TYPESD,NIVEAU,M(IAN2),M(IAN3),M(IANC),
     +                   M(IANI),M(IANJ),IANL,NUMREC)
         ELSE IF ( TYPESD .EQ. 'COOR' ) THEN
            IAN2 = M( IADRES + 8  )
            IAN3 = M( IADRES + 11 )
            IAN4 = M( IADRES + 14 )
            IF ( IPAS .EQ. 1 ) THEN
                IF ( NFICC .NE. 0 ) THEN
                   NFICC = NFCOOR(NUMBER)
                   READ (NFICC) LONG,(M(IAN4+I-1),I=1,LONG)
                   NFICC = 0
                END IF
            END IF
            CALL INFOCO(M,IOPT,TYPESD,NICOOR(NUMBER),M(IAN2),M(IAN3),
     +                  M(IAN4),NUMREC,XREC,YREC,ZREC)
         ELSE IF ( TYPESD .EQ. 'B   ' ) THEN
            IAN2 = M( IADRES + 8  )
            IAN3 = M( IADRES + 11 )
            IAN4 = M( IADRES + 14 )
            CALL INFOBB(M,IOPT,TYPESD,NIB(NUMBER),M(IAN2),M(IAN3),
     +                      M(IAN4),M(IAN4),NUMREC)
            IF ( IOPT .EQ. - 1 ) THEN
               ND = M( IAN2 + 8 )
               IF ( ND .EQ. 0 ) THEN
                  CALL IMBND0(M,M,M,M,NFIC0,NIMAIL(NUMBER),NFIC0,
     +                        NIB(NUMBER),NUMREC)
               END IF
            END IF
         END IF
         GO TO 15
   17    CONTINUE
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '50' ) THEN
         IMPRES(1,1) = 'MAILLAGE                            '
         IMPRES(1,2) = 'MESH                                '
         IMPRES(2,1) = '     RIEN (TEST SEUL)          : 0  '
         IMPRES(2,2) = '     NOTHING (CHECK ONLY)      : 0  '
         IMPRES(3,1) = '  ** ARETES PEAU (TOUTES)      : 1  '
         IMPRES(3,2) = '  ** SURFACE EDGES (ALL)       : 1  '
         IMPRES(4,1) = '     ARETES PEAU (VISIBLES)    : 2  '
         IMPRES(4,2) = '     SURFACE EDGES (VISIBLE)   : 2  '
         IMPRES(5,1) = '     ARETES PEAU (INVISIBLES)  : 3  '
         IMPRES(5,2) = '     SURFACE EDGES (INVISIBLE) : 3  '
         IMPRES(6,1) = '     SHRINK PEAU (TOUTES FACES): 4  '
         IMPRES(6,2) = '     SHRINK SURFACE (ALL FACES): 4  '
         IMPRES(7,1) = '     SHRINK PEAU (FACES VUES)  : 5  '
         IMPRES(7,2) = '     SHRINK SURFACE (SEEN FACES): 5 '
         IMPRES(8,1) = '     SHRINK PEAU (F. NON VUES) : 6  '
         IMPRES(8,2) = '     SHRINK SURFACE (HIDDEN F.): 6  '
         IMPRES(9,1) = '  ** TOUS LES ELEMENTS         : 7  '
         IMPRES(9,2) = '  ** ALL ELEMENTS              : 7  '
         IMPRES(10,1) = '     TOUS LES ELEMENTS SHRINKES: 8 ?'
         IMPRES(10,2) = '     ALL SHRINKED ELEMENTS     : 8 ?'
         WRITE (IMPRIM,1063) (IMPRES(I,ILANG+1),I=1,10)
         NOPMAX = 8
         NOPTPR = NOPTRA(1)
         CALL LIBENT(NOPTRA(1))
         NOPTRA(1) = MAX( 0      , NOPTRA(1) )
         NOPTRA(1) = MIN( NOPMAX , NOPTRA(1) )
         IF ( NOPTRA(2).EQ.21 .AND. NOPTRA(1).NE.1 ) THEN
            IF ( ILANG .EQ. 0 ) THEN
               CALL BIP(1)
               WRITE(IMPRIM,6030)
               NOPTRA(1) = 1
            ELSE
               CALL BIP(1)
               WRITE(IMPRIM,6031)
               NOPTRA(1) = 1
            ENDIF
         ENDIF
         ITEM = NOPTRA(1)
         IF ( ITEM.EQ.1 .OR. ITEM.EQ.4 .OR. ITEM.EQ.8 ) EXIST=.FALSE.
         IF ( ITEM.EQ.1 .OR. ITEM.EQ.4 .OR. ITEM.EQ.8 ) EXISTD=.FALSE.
C        ----- CODAGE DU TYPE D'IMPRESSION DE LA DEFORMEE
         IF ( ABS(NOPTRA(2)/10) .EQ. 1 ) THEN
            IMPRES(1,1) = '  MAILLAGE DEFORMEE                 '
            IMPRES(1,2) = '  DEFORMED MESH                     '
            WRITE (IMPRIM,1063) (IMPRES(I,ILANG+1),I=1,10)
            NOPTP2 = NOPTRA(2)
            CALL LIBENT (I)
            IF ( I.LT.0 .OR. I.GT.8 ) I=1
            NOPTRA(2) = 10+I
         ENDIF
         IF (NOPTPR .LE. 0) NOPTRA(1) = -NOPTRA(1)
         IF (ITRAC .EQ. 2) THEN
             IF (NOPTP2 .LE. 0) NOPTRA(2) = -NOPTRA(2)
         ENDIF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '51' ) THEN
         NOPTRA(1) = -NOPTRA(1)
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '52' ) THEN
         NOPT = ABS(NOPTRA(2))
         IF ( NOPT.LT.10 .OR. NOPT.GE.20. ) GOTO 5004
         NOPTRA(2) = -NOPTRA(2)
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '53' ) THEN
         IMPRES(11,1) = ' CRITERE DE COPLANERITE           ? '
         IMPRES(11,2) = ' COPLANARITY CRITERIUM              ? '
  665    WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( EPS )
         IF ( EPS.LE.0 ) THEN
            CALL BIP(1)
            GOTO 665
         ENDIF
         INAF1 = 0
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '54' ) THEN
         REMPLI = .NOT.REMPLI
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '55' ) THEN
           IF (ABS(NOPTRA(1)) .EQ. 2 .OR. ABS(NOPTRA(1)) .EQ. 3) THEN
            IMPRES(1,1) = ' NOMBRE DE NUMERO SELECTIONNES     '
            IMPRES(1,2) = ' NUMBER OF REFERENCES              '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            CALL LIBENT(ISELFA(1))
             ISELFA(1)=MIN(ISELFA(1),10)
            DO 54 J = 1 , ISELFA(1)
              IMPRES(1,1) = '  NUMERO DE LA REFERENCE         '
              IMPRES(1,2) = ' REFERENCE NUMBER                '
              WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
              CALL LIBENT(ISELFA(J+1))
   54       CONTINUE
          ENDIF
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '56' ) THEN
         MIXT = .NOT. MIXT
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '70' ) THEN
  721    CONTINUE
         IMPRES(1,1) = ' PAS DE NUMERO : 0                  '
         IMPRES(1,2) = ' NO NUMBER     : 0                  '
         IMPRES(2,1) = ' ELEMENT : 1 - NOEUD : 3            '
         IMPRES(2,2) = ' ELEMENT : 1 - NODE  : 3            '
         IMPRES(3,1) = ' SOUS-DOMAINE       : 4             '
         IMPRES(3,2) = ' SUB-DOMAIN         : 4             '
         IMPRES(4,1) = ' REFERENCE (TOUTES) : 5             '
         IMPRES(4,2) = ' REFERENCE (ALL)    : 5             '
         IMPRES(5,1) = ' REFERENCE NOEUDS   : 7             '
         IMPRES(5,2) = ' REFERENCE NODES    : 7             '
         IMPRES(6,1) = ' REFERENCE ARETES   : 8             '
         IMPRES(6,2) = ' REFERENCE EDGES    : 8             '
         IMPRES(7,1) = ' REFERENCE ARETES   : 8 - FACES  : 9'
         IMPRES(7,2) = ' REFERENCE EDGES    : 8 - FACES  : 9'
         WRITE (IMPRIM,1120) (IMPRES(I,ILANG+1),I=1,5),
     +                        IMPRES(NDIM+4,ILANG+1)
         CALL LIBENT(NOPTRA(3))
         IF (NOPTRA(3) .EQ. 2 .OR. NOPTRA(3).GT.9 .OR.
     +       NOPTRA(3) .EQ. 6) THEN
           IMPRES(2,1) = ' REPONSE INCORRECTE                 '
           IMPRES(2,2) = ' WRONG ANSWER                       '
           WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
           GOTO 721
         ENDIF
        IF ( NOPTRA(3) .GE. 4 ) THEN
               IMPRES(2,1) = '  POUR TOUS NUMEROS  :  0           '
               IMPRES(2,2) = '  FOR ALL NUMBERS    :  0           '
               IMPRES(3,1) = '  DE NUMERO N DONNE  :  N ?         '
               IMPRES(3,2) = '  OF GIVEN NUMBER N  :  N ?         '
               IF ( NOPTRA(3) .NE. 4 ) THEN
                  IMPRES(1,1) = ' REFERENCE                          '
                  IMPRES(1,2) = ' REFERENCE                          '
                  WRITE (IMPRIM,1130) (IMPRES(I,ILANG+1),I=1,3)
         ELSE
                  IMPRES(1,1) = ' SOUS-DOMAINE                       '
                  IMPRES(1,2) = ' SUB-DOMAIN                         '
                  WRITE (IMPRIM,1130) (IMPRES(I,ILANG+1),I=1,3)
               END IF
               CALL LIBENT( NOPTRA(4) )
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '80' ) THEN
C        ---   DEFINIR LE TRAIT   ---
         IMPRES(2,1) = ' CONTINU  : 1  --   POINTILLE : 2   '
         IMPRES(2,2) = ' SOLID    : 1  --   DOTTED  : 2   '
         IMPRES(3,1) = ' TIRETE   : 3  --   MIXTE     : 4 ? '
         IMPRES(3,2) = ' DASHED   : 3  --   MIXED   : 4 ? '
         IF ( NOPTRA(1) .NE. 0 ) THEN
            IMPRES(1,1) = ' MAILLAGE                           '
            IMPRES(1,2) = ' MESH                               '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(5) = ITRAIT - 1
         END IF
         IF ( ABS(NOPTRA(2))/10 .EQ. 1 ) THEN
            IMPRES(1,1) = ' DEFORME                            '
            IMPRES(1,2) = ' DEFORMED MESH                      '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(6) = ITRAIT - 1
         ELSE IF ( ABS(NOPTRA(2))/10 .EQ. 2 ) THEN
            IMPRES(1,1) = ' ISOVALEURS                         '
            IMPRES(1,2) = ' ISOVALUES                          '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(6) = ITRAIT - 1
         ELSE
            NOPTRA(6) = 0
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '21' ) THEN
  351    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. B       ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. B    ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICB)
         IF ( NFB(NUMBER) .NE. 0 ) CLOSE ( NFB(NUMBER) )
         CALL TRUNIT(NFB(NUMBER))
         CALL OUVRIR(NFB(NUMBER),FICB,'OLD,UNFORMATTED',0,IOSTAT)
         IF ( IOSTAT .NE. 0 ) THEN
            CALL BIP(2)
            WRITE (IMPRIM,2000) NFB(NUMBER),FICB
            GO TO 351
         END IF
         NOMB(NUMBER) = FICB
         CALL NIVLIB(M,'B   ',NIB(NUMBER),1)
         CALL SDREST(M,'B   ',NFB(NUMBER),NIB(NUMBER),NZB,16,NCB,IAB)
C         IAB2 = M( IAB + 8 )
         IMOD = 1
         IMAO = MAX(IMAO,1)
         IOPTVU(NUMBER,IMA) = 0
         ANGVI(NUMBER,IMA) = ANGVI(NUMBER,IMAO)
         ANGEL(NUMBER,IMA) = ANGEL(NUMBER,IMAO)
         ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMAO)
         IB = .TRUE.
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '22' ) THEN
C        ---   LE RAPPORT D'AMPLIFICATION   ---
         RAPPRE = RAPORT
         IMPRES(11,1) = ' RAPPORT DE DEFORMATION           ? '
         IMPRES(11,2) = ' DEFORMATION RATIO                ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( RAPORT )
         IF ( RAPORT .NE. RAPPRE ) IB = .TRUE.
         IMOD = 1
         IMAO = MAX(IMAO,1)
         IOPTVU(NUMBER,IMA) = 0
         ANGVI(NUMBER,IMA) = ANGVI(NUMBER,IMAO)
         ANGEL(NUMBER,IMA) = ANGEL(NUMBER,IMAO)
         ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMAO)
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '23' ) THEN
C        ---   CAS D'UN SHRINK    ---
         IF ( NOPTRA(1).EQ.4 ) THEN
            IMPRES(11,1) = ' COEFFICIENT DE SHRINK            ? '
            IMPRES(11,2) = ' SHRINK RATIO                     ? '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBRSP( SHRINK )
            SHRINK = MIN ( .95 , SHRINK )
            SHRINK = MAX ( .25 , SHRINK )
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '27' ) THEN
         IMPRES(11,1) = ' NUMERO DU TABLEAU B4 CHOISI      ? '
         IMPRES(11,2) = ' NUMBER OF ARRAY B4 CHOSEN        ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT( NTAB4 )
         IB = .TRUE.
         IMOD = 1
         IMAO = MAX(IMAO,1)
         IOPTVU(NUMBER,IMA) = 0
         ANGVI(NUMBER,IMA) = ANGVI(NUMBER,IMAO)
         ANGEL(NUMBER,IMA) = ANGEL(NUMBER,IMAO)
         ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMAO)
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '45' .OR. OUINON(1:2) .EQ. '46' .OR.
     +          OUINON(1:2) .EQ. '25' .OR. OUINON(1:2) .EQ. '71' .OR.
     +          OUINON(1:2) .EQ. '72' .OR. OUINON(1:2) .EQ. '26' .OR.
     +          OUINON(1:2) .EQ. '34' .OR. OUINON(1:2) .EQ. '32' ) THEN
C
C        ACTION SUR LES ISOVALEURS
C
        CALL  VALISO(OUINON,SPECTR,NEQUI,IEQUI,NOPTRA,VALEUR,VALIMP,
     +                  COLIMP,IMOD,NDT,NINCFV,1)
         IF (OUINON(1:2) .EQ. '32') THEN
          IB = .TRUE.
          EXIST = .FALSE.
          EXISTD = .FALSE.
          IMOD = 1
          IMAO = MAX(IMAO,1)
          IOPTVU(NUMBER,IMA) = 0
          ANGVI(NUMBER,IMA) = ANGVI(NUMBER,IMAO)
          ANGEL(NUMBER,IMA) = ANGEL(NUMBER,IMAO)
          ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMAO)
         ENDIF
        GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '28' ) THEN
C        ---   CAS D'UNE FLECHE    ---
         IMPRES(1,1) = ' SANS EXTREMITE                 :  1'
         IMPRES(1,2) = ' WITHOUT ENDPOINT               :  1'
         IMPRES(2,1) = ' EXTREMITE CONIQUE PRPRTIONEL.  :  2'
         IMPRES(2,2) = ' CONICAL AND PROPORTIONAL END   :  2'
   30    WRITE (IMPRIM,6001) (IMPRES(I,ILANG+1),I=1,2)
         CALL LIBENT( IFLEC )
         IF (ABS(IFLEC) .NE. 1 .AND. ABS(IFLEC) .NE. 2) THEN
            CALL BIP(1)
            GOTO 30
         ENDIF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '29' ) THEN
C        ---   CAS D'UNE FLECHE    ---
         IMPRES(11,1) = ' LONGUEUR MAXI EN CM.             ? '
         IMPRES(11,2) = ' MAX LENGHT IN CM.                ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( FLECHE )
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '24' ) THEN
C        ---   LE CAS DE CHARGE   ---
         CALL SDREST(M,'B   ',NFB(NUMBER),NIB(NUMBER),NZB,16,NCB,IAB)
         IAB2 = M( IAB + 8 )
         NDSM = M( IAB2 + 2 )
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,1101) NDSM
         ELSE
            WRITE (IMPRIM,1100) NDSM
         END IF
         CALL LIBENT( NDSMT )
         NDSMT = MIN ( NDSMT,NDSM )
         IMOD = 1
         IMAO = MAX(IMAO,1)
         IOPTVU(NUMBER,IMA) = 0
         ANGVI(NUMBER,IMA) = ANGVI(NUMBER,IMAO)
         ANGEL(NUMBER,IMA) = ANGEL(NUMBER,IMAO)
         ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMAO)
         IB = .TRUE.
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '15' ) THEN
         IF ( PILE(NUMBER) .EQ. 0 ) THEN
            IMPRES(1,1) = ' PREMIER PASSAGE : VALEUR FIXE      '
            IMPRES(1,2) = ' FIRST TIME      : FIXED VALUE      '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            GO TO 5004
         END IF
         IF ( IOPTVU(NUMBER,IMAO) .EQ. 0 ) THEN
            IOPTVU(NUMBER,IMAO) = 1
         ELSE
            IOPTVU(NUMBER,IMAO) = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '35' ) THEN
         IF ( NOPTRA(2) .EQ. 20 ) THEN
            NOPTRA(2) = 21
            NOPTRA(1) = 1
         ELSE
            NOPTRA(2) = 20
         ENDIF
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '88' ) THEN
         IF ( CONANC ) THEN
            IMPRES(1,1) = ' PREMIER PASSAGE : IMPOSSIBLE       '
            IMPRES(1,2) = ' FIRST TIME      : IMPOSSIBLE       '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            GO TO 5004
         ENDIF
         IMPRES(2,1) = ' ATTENUEE       ----- 1             '
         IMPRES(2,2) = ' LOW            ----- 1             '
         IMPRES(3,1) = ' NORMALE        ----- 2             '
         IMPRES(3,2) = ' NORMAL         ----- 2             '
         IMPRES(4,1) = ' ACCENTUEE      ----- 3             '
         IMPRES(4,2) = ' HIGH           ----- 3             '
         IMPRES(1,1) = ' NON            ----- 0             '
         IMPRES(1,2) = ' NO             ----- 0             '
         WRITE (IMPRIM,1120) (IMPRES(I,ILANG+1),I=1,4)
         CALL LIBENT( LSTERE )
         IF ( LSTERE.LT.0 .OR. LSTERE.GT.3 ) LSTERE = 0
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '60' ) THEN
        IF ( IELEG .EQ. 0 ) THEN
            IELEG = 1
         ELSE
            IELEG = 0
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '16' .OR. OUINON(1:2) .EQ. '17'
     +     .OR. OUINON(1:2) .EQ. '18' ) THEN
         EXIST = .FALSE.
         EXISTD = .FALSE.
         IF ( ABS(NOPTRA(2))/10 .EQ. 1 ) IB = .TRUE.
         IMOD = IMOD + 1
         IF ( IMOD .EQ. 1 .OR. IMAO .EQ. 0 ) THEN
            IMAO = MAX(IMAO,1)
            IOPTVU(NUMBER,IMA) = IOPTVU(NUMBER,IMAO)
            ANGVI(NUMBER,IMA) = ANGVI(NUMBER,IMAO)
            ANGEL(NUMBER,IMA) = ANGEL(NUMBER,IMAO)
            ALPHA(NUMBER,IMA) = ALPHA(NUMBER,IMAO)
            DO 22 I=1,3
               OBS(NUMBER,IMA,I) = OBS(NUMBER,IMAO,I)
               PVU(NUMBER,IMA,I) = PVU(NUMBER,IMAO,I)
   22       CONTINUE
         END IF
         IF ( OUINON(1:2) .EQ. '16' ) THEN
            IOPTVU(NUMBER,IMA) = 0
            IMPRES(11,1) = ' LONGIT. LATIT. OUVERTURE (DEGRE) ? '
            IMPRES(11,2) = ' LONGIT. LATIT.  APERTURE (DEGRE) ? '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBRSP(VISEE)
            CALL LIBRSP(ELEVA)
            CALL LIBRSP(OUVER)
            PI = 3.1415926
            ANGVI(NUMBER,IMA) = PI * VISEE / 180.
            ANGEL(NUMBER,IMA) = PI * ELEVA / 180.
            ALPHA(NUMBER,IMA) = PI * OUVER / 180.
         ELSE IF ( OUINON(1:2) .EQ. '17' ) THEN
            IOPTVU(NUMBER,IMA) = 1
            IMPRES(11,1) = ' POINT REGARDE        ( X Y Z )   ? '
            IMPRES(11,2) = ' VIEWED POINT         ( X Y Z )   ? '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBRSP(POIVU(1))
            CALL LIBRSP(POIVU(2))
            CALL LIBRSP(POIVU(3))
            PVU(NUMBER,IMA,1) = POIVU(1)
            PVU(NUMBER,IMA,2) = POIVU(2)
            PVU(NUMBER,IMA,3) = POIVU(3)
         ELSE IF ( OUINON(1:2) .EQ. '18' ) THEN
            IOPTVU(NUMBER,IMA) = 1
            IMPRES(11,1) = ' POINT D''OBSERVATION   ( X Y Z )   ? '
            IMPRES(11,2) = ' OBSERVATION POINT     ( X Y Z )   ? '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBRSP(POIOB(1))
            CALL LIBRSP(POIOB(2))
            CALL LIBRSP(POIOB(3))
            OBS(NUMBER,IMA,1) = POIOB(1)
            OBS(NUMBER,IMA,2) = POIOB(2)
            OBS(NUMBER,IMA,3) = POIOB(3)
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '41' ) THEN
         IF ( ABS( NOPTRA(2)) .NE. 3 ) GOTO 5004
         NOPTRA(2) = -NOPTRA(2)
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '36' ) THEN
         IF ( ABS( NOPTRA(2)) .NE. 3 ) GOTO 5004
         NOPTRA(2)=ABS(NOPTRA(2))
         TRACFL = .NOT.TRACFL
         GOTO 5004
C -----------
      ELSE
C        ---   MAUVAIS CHOIX :
         CALL BIP(1)
         IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
         IMPRES(1,2) = ' CHOICE NOT AVAILABLE : RETYPE NUMBER'
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         GO TO 5004
      END IF
C     ---   UNE FENETRE   ---
   45 CONTINUE
      NFMAI1 = 0
      NFCOO1 = NFCOOR(NUMBER)
      NUMNO = NUMBER
      NFICC = 0
      IF ( LSTERE .NE. 0 ) THEN
        OUVERR = PI * OUVER / 180.
        DISTOR = (PVU(NUMBER,IMA1,1)-OBS(NUMBER,IMA1,1)) ** 2
     +       + (PVU(NUMBER,IMA1,2)-OBS(NUMBER,IMA1,2)) ** 2
     +       + (PVU(NUMBER,IMA1,3)-OBS(NUMBER,IMA1,3)) ** 2
        DISTOR = SQRT(DISTOR)
        DISTOR = DISTOR * TAN(OUVERR) / 50. * FLOAT( LSTERE )
        ISTER =  STEREO(.TRUE.,DISTOR)
        IF (ISTER .NE. 0) THEN
          IF (ILANG .EQ. 0) THEN
             WRITE(IMPRIM,6042)
          ELSE
             WRITE(IMPRIM,6043)
          ENDIF
        ENDIF
      ELSE
        ISTER = STEREO(.FALSE.,DISTOR)
      ENDIF
      CALL TRMC3G (M,M,M,IPAS,NFMAI1,NIMAIL,NFCOO1,NICOOR,
     +                NFB,NIB,NOPTRA,VALEUR,INDIC,ICMG,IB,
     +                SPECTR,COLIMP,VALIMP,ISELFA)
C     ------   NOUVEAU TRACE    ------
   46 CONTINUE
      IF ( IPAS .NE. 4 ) THEN
         GO TO 3
      ELSE
C        ----------------------------------------------
C        ------   FIN ET SAUVEGARDE EVENTUELLE   ------
C        ----------------------------------------------
         DO 47 I=1,10
            IF ( NFB(I) .NE. 0 ) CLOSE (NFB(I))
   47    CONTINUE
         RETURN
      END IF
      END
