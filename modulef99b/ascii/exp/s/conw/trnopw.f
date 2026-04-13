      SUBROUTINE TRNOPW(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRNOPO ( DESSIN DE MAILLAGE 2D )
C  ---      OU DE TRGEOM ( DESSIN DE MAILLAGE 3D )
C        POUR APOLLO , TEKTRO , BENSON OU AUTRE ( UTILISE F3D )
C  IN :
C  ---
C  M,XM,DM : LE SUPER TABLEAU
C  IPAS    : 1 : PREMIER APPEL
C            2 : NOUVEL APPEL AVEC UNE SD DIFFERENTE
C            3 : NOUVEL APPEL AVEC UN MASQUE DIFFERENT
C            4 : FIN ET SAUVEGARDE EVENTUELLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL. GEORGE  B. MULLER E. SALTEL INRIA 1986 - 1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10),
     +             CHAINE(2),NOPNEW
      CHARACTER*4 OUINON,TYPESD,IMPRES(11,2)*44,NUMALP*1,
     +            BUFFER*2,NOMF
      LOGICAL ITEST,ISORT,FCUR,CONANC,ALL
      INTEGER PILE,STEREO
      DIMENSION NOPTRA(8),NZNOPO(19),NZGEOM(25),NZB(16),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10),ISELFA(11),NADCOR(2,10)
      DIMENSION M(*),XM(*)
      DOUBLE PRECISION DM(*)
      LOGICAL SOFTCO,EXIST,EXISTM,LCUT,EXISTD,REMPLI,TRACFL,LVIDE
      COMMON /TRAVA1/ IFIL(29),IMPRE,IMPLEC,INILEC,IFI
C     ******  UTILITAIRES :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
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
      COMMON/ CTRQNO /NUMNO,NUMB,NINOPO,NFCOOR,NICOOR,NFB,NIB,NOPTRA,
     +                NFICBE
C     ******  PILE DES NOMS DES NOPO ET DE B :
      COMMON/ CTRQSD /NOMNOP,NOMB,NOMCOO
C     ******  CONDITIONS D'OBSERVATIONS 3D :
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C     ******  ZOOM 3D :
      COMMON/ COMTGZ /IEZOM1,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
C     ****** POINTEUR SUR DES TABLEAUX DES ARETES NON COPLANAIRES SEUL
C             INAF2 EST UTILISE
      COMMON/ COMVI1 / INAF2,INAFI,IAMAIL,IALITY,IALIPO,II12(7)
C     ****** CRITERE DE COPLANERITE
      COMMON/ COMEPS / EPS
C     ****** COMMON LOGIQUE
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,ALL,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)
 1000 FORMAT(5X,' NOM DU NOUVEAU FICHIER DE MAILLAGE       ? ' )
 1001 FORMAT(5X,' NAME OF NEW FILE CONTAINING THE MESH     ? ' )
 2000 FORMAT('  %% ERREUR TRNOPW : MAUVAIS NOM DE FICHIER OU ',
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)
 2001 FORMAT('  %% ERROR TRNOPW : WRONG FILE NAME         OR ',
     +       'FILE ',I2,' ALREADY OPEN    : ',A)
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1100 FORMAT('  -- CAS DE CHARGE A DESSINER ( ENTRE 1 ET ',I3,' ) ? ')
 1101 FORMAT('  -- LOAD CASE TO PLOT ( FROM 1 TO ',I3,' )  ? ')
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
 1140 FORMAT('  -- SAUVER LES MODIFICATIONS POUR ',A,' (OUI-NON) ?')
 1141 FORMAT('  -- SAVE MODIFICATIONS FOR ',A,' (YES-NO ) ?')
 3140 FORMAT(A37,A)
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6002 FORMAT(A)
 6006 FORMAT(A,A/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
 6008 FORMAT(A,3(G15.7)/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
 6010 FORMAT(' -- TRACE : 0 ,  ETAT ACTUEL : VOIR , FINIR : FIN ',/
     +       ' --         OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- PLOT  : 0 , CURRENT STATUS : VIEW ,    END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?')
 6012 FORMAT(' -- POUR UTILISER LA STEREOSCOPIE : ',/,
     +       '        IL FAUT ETRE EN MODE BORROW ET SUR UN TERMINAL ',
     +       '         DISPOSANT DE PLUS DE 256 COULEURS ')
 6013 FORMAT(' -- TO USE THE STEREOSCOPY : ',/,
     +       '        YOU MUST BE IN BORROW MODE WITH 256 COLORS ')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      ISELFA(1) = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      KFLAG  = 0
      EPS = 1.E-5
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,6
         NOPTRA(I) = 0
    1 CONTINUE
      NOPTRA(1) = 1
      NOPTRA(5) = 0
      IELEG  = 1
      IEZOOM = 0
      LSTERE = 0
      IEZOM1 = IEZOOM
      RAPORT = 100.
      SHRINK = .8
C     NTAB4 VALEUR DU TABLEAU B4 EST INCHANGE
      NTAB4  = 1
      NCAS   = 1
      LUXE   = 0
      IVERT  = 3
      REMPLI = .TRUE.
      CONANC = .TRUE.
      DO 2 I=1,10
         NOMNOP(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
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
C             ------  ETAT OU RECHERCHE DE LA SD NOPO  ------
C             -----------------------------------------------
C     ----------------------------------------------------------------
 5000 CONTINUE
      IF ( KFLAG .NE. 0 ) THEN
         IMA = PILE(NUMBER)
         NDIM = 2
         IF ( NINOPO(NUMBER) .LT. 0 ) NDIM = 3
         IF ( IMA .EQ. 0 .AND. IMOD .EQ. 0 ) THEN
C           ---   PREMIER PASSAGE POUR CETTE S.D.   ---
            IMOD = 1
            IVERTI(NUMBER,1) = IVERT
            DMIN(NUMBER,1) = SQRT( RINFO('PETIT') ) * 2.
            DMAX(NUMBER,1) = SQRT( RINFO('GRAND') ) / 2.
            NDIM = 2
            IF ( NINOPO(NUMBER) .LT. 0 ) THEN
               NDIM = 3
               VISEE = 30.
               ELEVA = 30.
               OUVER = 10.
               IOPTVU(NUMBER,1) = 0
               PI = 3.1415926
               ANGVI(NUMBER,1) = PI * VISEE / 180.
               ANGEL(NUMBER,1) = PI * ELEVA / 180.
               ALPHA(NUMBER,1) = PI * OUVER / 180.
            END IF
         END IF
C        ---   ETAT ACTUEL   ---
         NBRESD = MAX( NBRESD,NUMBER )
         WRITE (IMPRIM,6000)
         LONGN = MIN( LEN(FICNOP) + 6 , 72 )
         IMPRES(11,1) = ' | 10 | TYPE DU DESSIN            | '
         IMPRES(11,2) = ' | 10 | PLOT TYPE                 | '
         IMPRES(1,1) = 'MAILLAGE SEUL                       '
         IMPRES(1,2) = 'MESH ONLY                           '
         IMPRES(2,1) = 'MAILLAGE ET SA DEFORMEE             '
         IMPRES(2,2) = 'MESH AND DEFORMATION                '
         ITRAC = 1
         IF ( NOPTRA(2) .NE. 0 ) ITRAC = 2
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITRAC,ILANG+1)
         IMPRES(11,1) = ' | 11 | NUMERO DU PERIPHERIQUE    | '
         IMPRES(11,2) = ' | 11 | DEVICE NUMBER             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1) ,ITERM
         IMPRES(11,1) = ' | 20 | MAILLAGE A DESSINER       | '
         IMPRES(11,2) = ' | 20 | MESH TO PLOT              | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICNOP(1:LONGN)
         IF ( NOPTRA(2) .NE. 0 ) THEN
            LONGB = MIN( LEN(FICB) , 72 )
            IMPRES(11,1) = ' | 21 | S.D. B UTILISEE           | '
            IMPRES(11,2) = ' | 21 | S.D. B USED               | '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICB(1:LONGB)
            IMPRES(11,1) = ' | 22 | RAPPORT DE DEFORMATION    | '
            IMPRES(11,2) = ' | 22 | DEFORMATION RATIO         | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),RAPORT
            IMPRES(11,1) = ' | 24 | CAS DE CHARGE             | '
            IMPRES(11,2) = ' | 24 | LOAD CASE                 | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NCAS
         END IF
         IMA = PILE(NUMBER)
         IMA1 = MAX(MOD(IMA+MIN(IMOD,1),5),1)
         IF ( NDIM .EQ. 3 ) THEN
            IMPRES(1,1) = 'LONGITUDE / OX  LATITUDE  OUVERTURE  '
            IMPRES(1,2) = 'LONGITUDE / OX  LATITUDE  APERTURE   '
            IMPRES(2,1) = 'POINT REGARDE   POINT OBSERVATEUR    '
            IMPRES(2,2) = 'VIEWED POINT   VIEWING POINT         '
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
     +          PVU(NUMBER,IMA1,1),PVU(NUMBER,IMA1,2),PVU(NUMBER,IMA1,3)
               IMPRES(11,1) = ' | 18 | POINT D''OBSERVATION       | '
               IMPRES(11,2) = ' | 18 | OBSERVATION POINT         | '
               WRITE (IMPRIM,6008) IMPRES(11,ILANG+1),
     +          OBS(NUMBER,IMA1,1),OBS(NUMBER,IMA1,2),OBS(NUMBER,IMA1,3)
            END IF
         END IF
         IMPRES(11,1) = ' | 31 | QUESTIONS SUR CE MAILLAGE | '
         IMPRES(11,2) = ' | 31 | QUESTIONS ABOUT THIS MESH | '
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
         IMPRES(11,2) = ' | 50 | ITEMS TO BE PLOTTED       | '
         IMPRES(1,1) = 'PAS DE MAILLAGE                     '
         IMPRES(1,2) = 'NO MESH                             '
         IF ( NDIM .EQ. 2 ) THEN
            IMPRES(2,1) = 'TRIANGULATION                       '
            IMPRES(2,2) = 'TRIANGULATION                       '
            IMPRES(3,1) = 'CONTOUR GEOMETRIQUE                 '
            IMPRES(3,2) = 'GEOMETRIC BOUNDARY                  '
            IMPRES(4,1) = 'FRONTIERE REFERENCEE                '
            IMPRES(4,2) = 'REFERENCED BOUNDARY                 '
            IMPRES(5,1) = 'MAILLAGE SHRINKE                    '
            IMPRES(5,2) = 'SHRINKED MESH                       '
            NOPTRA(1) = MIN( ABS(NOPTRA(1)), 4 )
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                       IMPRES(ABS(NOPTRA(1))+1,ILANG+1)
            IF ( NOPTRA(1) .EQ. 4 ) THEN
               IMPRES(11,1) = ' | 23 | COEFFICIENT DE SHRINK     | '
               IMPRES(11,2) = ' | 23 | SHRINK RATIO              | '
               WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),SHRINK
            END IF
         IF ( ITRAC.EQ.2) THEN
           IMPRES(11,1) = ' | 50 | ITEMS TRACES ( DEFORMEE ) | '
           IMPRES(11,2) = ' | 50 | ITEMS PLOTTED (DEFORM)    | '
           NOPT = ABS(NOPTRA(2))
           WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                       IMPRES(ABS(NOPT),ILANG + 1 )
         ENDIF
         ELSE                       
            IMPRES(2,1) = 'ARETES DE LA PEAU (TOUTES)          '
            IMPRES(2,2) = 'EDGES OF OUTER SURFACE (ALL)        '
            IMPRES(3,1) = 'ARETES DE LA PEAU (VISIBLES)        '
            IMPRES(3,2) = 'EDGES OF OUTER SURFACE (VISIBLE)    '
            IMPRES(4,1) = 'ARETES DE LA PEAU (CACHEES)         '
            IMPRES(4,2) = 'EDGES OF OUTER SURFACE (INVISIBLE)  '
            IMPRES(5,1) = 'PEAU SHRINKEE (TOUTES FACES)        '
            IMPRES(5,2) = 'SHRINKED OUTER SURFACE (ALL FACES)  '
            IMPRES(6,1) = 'SHRINK DE LA PEAU (FACES VUES)      '
            IMPRES(6,2) = 'SHRINKED OUTER SURFACE (VIS. FACES) '
            IMPRES(7,1) = 'SHRINK OUTER SURFACE (UNSEEN FACES) '
            IMPRES(7,2) = 'SHRINKED OUTER SURFACE (INV. FACES) '
            IMPRES(8,1) = 'TOUS LES ELEMENTS                   '
            IMPRES(8,2) = 'ALL ELEMENTS                        '
            IMPRES(9,1) = 'TOUS LES ELEMENTS (SHRINK)          '
            IMPRES(9,2) = 'ALL ELEMENTS (SHRINKED)             '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                       IMPRES(ABS(NOPTRA(1))+1,ILANG + 1 )
            IF ( NOPTRA(1) .EQ. 4 .OR. NOPTRA(1) .EQ. 5 .OR.
     +           NOPTRA(1) .EQ. 6 .OR. NOPTRA(1) .EQ. 8 ) THEN
               IMPRES(11,1) = ' | 23 | COEFFICIENT DE SHRINK     | '
               IMPRES(11,2) = ' | 23 | SHRINK RATIO              | '
               WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),SHRINK
            END IF
            IMPRES(11,1) = ' | 51 | ARETES COPLANAIRES        | '
            IMPRES(11,2) = ' | 51 | COPLANAR EDGES            | '
            IF ( NOPTRA(1) .LT. 0  .OR.  NOPTRA(2) .LT. 0 ) THEN
               IMPRES(1,1) = 'TRACEES                             '
               IMPRES(1,2) = 'DISPLAYED                           '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
            ELSE
               IMPRES(1,1) = 'ELIMINEES                           '
               IMPRES(1,2) = 'ELIMINATED                          '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
            END IF
            IMPRES(11,1) = ' | 53 | CRITERE DE COPLANERITE    | '
            IMPRES(11,2) = ' | 53 | COPLANARITY CRITERIUM     | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),EPS
            IMPRES(10,1) = ' | 54 | REMPLISSAGE DES FACES     | '
            IMPRES(10,2) = ' | 54 | COLOUR-IN FACES           | '
            IF (REMPLI) THEN
             IMPRES(11,1) = ' FACES COLOREES                     '
             IMPRES(11,2) = ' COLOURED-IN FACES                  '
            ELSE
             IMPRES(11,1) = ' FACES COULEUR DU FOND              '
             IMPRES(11,2) = ' FACES IN BACKGROUND COLOR          '
            ENDIF
            WRITE (IMPRIM,6006) IMPRES(10,ILANG+1),IMPRES(11,ILANG+1)
            IF (NDIM .EQ. 3 .AND. (ABS(NOPTRA(1)) .EQ. 2 .OR.
     +          ABS(NOPTRA(1)) .EQ. 3)) THEN
             IMPRES(11,1) = ' | 55 | SELECTION DES FACES       | '
             IMPRES(11,2) = ' | 55 | SELECTION OF FACES        | '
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
            IF ( .NOT. ALL ) THEN
               IMPRES(1,1) = 'ORIENTEES                           '
               IMPRES(1,2) = 'ORIENTED                            '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
            ELSE
               IMPRES(1,1) = 'NON ORIENTEES                       '
               IMPRES(1,2) = 'NOT ORIENTED                        '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
            END IF
C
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
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(LSTERE+1,
     +             ILANG+1)
         END IF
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
         IMPRES(3,1) = 'POINTS                              '
         IMPRES(3,2) = 'POINTS                              '
         IMPRES(4,1) = 'NOEUDS                              '
         IMPRES(4,2) = 'NODES                               '
         IMPRES(5,1) = 'SOUS-DOMAINES                       '
         IMPRES(5,2) = 'SUB-DOMAINS                         '
         IMPRES(6,1) = 'TOUTES REFERENCES                   '
         IMPRES(6,2) = 'ALL REFERENCES                      '
         IMPRES(7,1) = 'REFERENCE DES POINTS                '
         IMPRES(7,2) = 'POINT REFERENCES                    '
         IMPRES(8,1) = 'REFERENCE DES NOEUDS                '
         IMPRES(8,2) = 'NODE REFERENCES                     '
         IMPRES(9,1) = 'REFERENCE DES ARETES                '
         IMPRES(9,2) = 'EDGE REFERENCES                     '
         IMPRES(10,1) = 'REFERENCE DES FACES                 '
         IMPRES(10,2) = 'FACE REFERENCES                     '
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
         IMPRES(11,1) = ' | 80 | TYPE DES TRAITS           | '
         IMPRES(11,2) = ' | 80 | LINE TYPE                 | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(5)+1,ILANG+1)
         WRITE (IMPRIM,6000)
      ELSE
         IMPRES(11,1) = ' NOM DU FICHIER DE MAILLAGE       ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING THE MESH ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICNOP)
         KFLAG = 0
         GO TO 5003
      END IF
      GO TO 5004
C     ----------------------------------------------------------------
C     ------   VERIFIER SI LA S.D. EXISTE DEJA   ---------------------
C     ----------------------------------------------------------------
 5003 CONTINUE
      IMOD = 0
C      ITRAC = 1   OPTIM
      NOPTRA(2) = 0
      DO 18 I=1,NBRESD
         IF ( FICNOP .EQ. NOMNOP(I) ) THEN
C           ---   FICHIER RETROUVE   ---
            KFLAG = I
            NUMBER = I
            GO TO 19
         ELSE
C           ---   FICHIER NOUVEAU    ---
            KFLAG = 0
         END IF
   18 CONTINUE
   19 CONTINUE
      IF ( KFLAG .EQ. 0 ) THEN
C        ---   LE FICHIER EST NOUVEAU   ---
         CALL TRUNIT (NFNOPO)
         CALL OUVRIR(NFNOPO,FICNOP,'OLD,UNFORMATTED',0,IOSTAT)
         NUMBER = NBRESD + 1
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR TRNOPW : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRNOPW : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6002) IMPRES(11,ILANG+1),TYPESD
            STOP
         END IF
         NOMNOP(NUMBER) = FICNOP
         IF (IOSTAT.NE.0) THEN
            IF ( ILANG.EQ.1 ) THEN
               WRITE(IMPRIM,2001) NFNOPO,FICNOP
            ELSE
               WRITE(IMPRIM,2000) NFNOPO,FICNOP
            END IF
            CLOSE (NFNOPO)
            NOMNOP(NUMBER) = ' '
            NUMBER = NUMBER - 1
            GO TO 5000
         END IF
         CALL SDLEC2(M,NFNOPO,'XTAB',IATAB,LTAB,TYPESD,NTAB,NIVSD)
         IMPRES(1,1) = '  ** LA S.D.                         '
         IMPRES(1,2) = '  ** THE D.S.                        '
         IMPRES(2,1) = ' , MAILLAGE :                        '
         IMPRES(2,2) = ' , MESH :                            '
         IMPRES(3,1) = ' EST RESTAUREE                       '
         IMPRES(3,2) = ' IS RESTORED                         '
         WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),TYPESD,
     +                      IMPRES(2,ILANG+1)(1:14),
     +                      NUMBER,IMPRES(3,ILANG+1)
         IF ( TYPESD .EQ. 'NOPO' ) THEN
            CALL NIVLIB(M,'NOPO',NIVEAU,1)
            CALL SDREST(M,'NOPO',NFNOPO,NIVEAU,NZNOPO,19,
     +                  NCNOPO,IANOPO)
            NINOPO(NUMBER) = NIVEAU
            IAN2 = M( IANOPO + 8 )
            NDIM = M( IAN2 )
            IF ( NDIM .EQ. 3 ) THEN
               NB2D   = M(IAN2 + 7) + M(IAN2 + 8)
               ALL = .FALSE.
               IF (NB2D .NE. 0) ALL = .TRUE.
               INNOPO = 1
               NCCF = 1
               NIVEA1 = NIVEAU
               CALL NIVLIB(M,'GEOM',NIVEAU,1)
               CALL NOPGEO(M,0,NIVEA1,0,NIVEAU,NCCF)
               NINOPO(NUMBER) = - NIVEAU
C
C              CONSTRUCTION DES POINTS SI BESOIN
C
               NCOPNP = M(IAN2 + 3)
               IF (NCOPNP .EQ. 1) THEN
                 NADCOR(1,NUMBER) = 0
                 NADCOR(2,NUMBER) = 1
               ELSE
                 INDNOE = M(IAN2 + 14)
                 WRITE(BUFFER,'(I2)') NIVEAU
                 NOMF = 'UE'//BUFFER
                 CALL READRE (2,NOMF,IADNOE,3*INDNOE,M,NSORT)
                 NADCOR(1,NUMBER) = INDNOE
                 NADCOR(2,NUMBER) = IADNOE
                 CALL NOENOP (M,XM,0,NIVEA1,XM(IADNOE))
C
C                 NOEUDS ET POINTS COINCIDENT
C
               ENDIF
C
C              DESTRUCTION DE LA S.D NOPO
C
               CALL TUERSD(M,'NOPO',NIVEA1,1)
            END IF
            CLOSE (NFNOPO)
            KFLAG = NUMBER
         ELSE IF ( TYPESD .EQ. 'GEOM' ) THEN
            NADCOR(1,NUMBER) = 0
            NADCOR(2,NUMBER) = 1
            CALL NIVLIB(M,'GEOM',NIVEAU,1)
C
C           REINITIALISATION DE NOPTRA(3) INDICATEUR DES NUMEROS
C
            NOPTRA(3) = 0
            INNOPO = 0
            CALL SDREST(M,'GEOM',NFNOPO,NIVEAU,NZGEOM,25,
     +                  NCGEOM,IAGEOM)
            CLOSE (NFNOPO)
            NINOPO(NUMBER) = - NIVEAU
            KFLAG = NUMBER
         ELSE
           IMPRES(11,1) = ' %% ERREUR TRNOPW : TYPE DE S.D. :  '
           IMPRES(11,2) = ' %% ERROR TRNOPW : BAD D.S. TYPE :  '
           WRITE (IMPRIM,6002) IMPRES(11,ILANG+1),TYPESD
           CLOSE (NFNOPO)
           NOMNOP(NUMBER) = ' '
           NUMBER = NUMBER - 1
         END IF
      END IF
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
         IF ( ITRAC .EQ. 1 ) THEN
            ITRAC = 2
            OUINON(1:2) = '21'
            NOPTRA(2) = 1
            GO TO 5001
         ELSE
            NOPTRA(2) = 0
         END IF
         IMOD = 1
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '11' ) THEN
C    CHANGEMENT DE DEVICE
        CALL ENDDEV(-ABS(ITERM))
        ITERM = 0
        CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '20' ) THEN
         DO 33 J=1,NBRESD
            IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED    :          ',
     +            NOMNOP(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMNOP(J)
            END IF
   33    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE MAILLAGE       ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING THE MESH ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICNOP)
C        DESTRUCTION DU TABLEAU DES ARETES NON COPLANAIRES
         CALL TUER('NAF2',M)
         CONANC = .TRUE.
         GO TO 5003
      ELSE IF ( OUINON(1:2) .EQ. '30' ) THEN
C        ---   TAILLE DU DESSIN EN CM :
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
         IMOD = 1
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '40' ) THEN
          IF ( LUXE .EQ. 0 ) THEN
             LUXE = 1
          ELSE
             LUXE = 0
          END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '31' ) THEN
         IF ( NINOPO(NUMBER) .LT. 0 ) THEN
            TYPESD = 'GEOM'
            NIVEAU = ABS( NINOPO(NUMBER) )
            WRITE (OUINON,'(A2,A1,A1)') 'GE',NUMALP(NIVEAU),'%'
         ELSE
            TYPESD = 'NOPO'
            NIVEAU = NINOPO(NUMBER)
            WRITE (OUINON,'(A2,A1,A1)') 'NO',NUMALP(NIVEAU),'%'
         END IF
         CALL TROUVE(NTYP,OUINON,IANOPO,L19,NUMC,M)
         IAN2 = M( IANOPO + 8  )
         IAN3 = M( IANOPO + 11 )
         IAN4 = M( IANOPO + 14 )
         IAN5 = M( IANOPO + 17 )
         IF ( TYPESD .EQ. 'GEOM' ) THEN
            IAN6 = M( IANOPO + 20 )
            IAN7 = M( IANOPO + 23 )
         END IF
   15    CONTINUE
         CALL CNVOIN(NOMNOP(NUMBER),TYPESD,IOPT,NUMREC,XREC,YREC,ZREC)
         IF ( IOPT .EQ. 0 ) THEN
   16       CONTINUE
            IF ( ILANG.EQ.1 ) THEN
               CALL REPONT(ILANG,ITEST,' -- END THE JOB               ')
            ELSE
               CALL REPONT(ILANG,ITEST,' -- FINIR                     ')
            END IF
            IF ( .NOT. ITEST ) GO TO 17
            IPAS = 4
            CALL ENDDEV(ABS(ITERM))
            GO TO 46
         END IF
         IF ( TYPESD .EQ. 'NOPO' ) THEN
            CALL INFONO(M,IOPT,TYPESD,NIVEAU,M(IAN2),M(IAN4),
     +                  M(IAN5),NUMREC,XREC,YREC,ZREC)
         ELSE
            CALL INFOGE(M,IOPT,TYPESD,ABS(NIVEAU),M(IAN2),M(IAN3),
     +           M(IAN4),M(IAN5),M(IAN6),M(IAN7),NUMREC,XREC,YREC,ZREC)
         END IF
         GO TO 15
   17    CONTINUE
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '50' ) THEN
         IMPRES(1,1) = 'MAILLAGE INITIAL                    '
         IMPRES(1,2) = 'INITIAL MESH                        '
         IF ( NDIM .EQ. 2 ) THEN
            IMPRES(2,1) = '     RIEN                    : 0    '
            IMPRES(2,2) = '     NOTHING                 : 0    '
            IMPRES(3,1) = '     TRIANGULATION           : 1    '
            IMPRES(3,2) = '     TRIANGULATION           : 1    '
            IMPRES(4,1) = '     CONTOUR GEOMETRIQUE     : 2    '
            IMPRES(4,2) = '     GEOMETRIC BOUNDARY      : 2    '
            IMPRES(5,1) = '     FRONTIERE REFERENCEE    : 3    '
            IMPRES(5,2) = '     REFERENCED BOUNDARY     : 3    '
            IMPRES(6,1) = '     SHRINK                  : 4  ? '
            IMPRES(6,2) = '     SHRINK                  : 4  ? '
            WRITE (IMPRIM,1060) (IMPRES(I,ILANG+1),I=1,6)
            NOPMAX = 4
         ELSE
            IMPRES(2,1) = '     RIEN (TEST SEUL)          : 0  '
            IMPRES(2,2) = '     NOTHING (CHECK ONLY)      : 0  '
            IMPRES(3,1) = '  ** ARETES PEAU (TOUTES)      : 1  '
            IMPRES(3,2) = '  ** OUTER SURFACE EDGES (ALL) : 1  '
            IMPRES(4,1) = '     ARETES PEAU (VISIBLES)    : 2  '
            IMPRES(4,2) = '     OUTER SURFACE EDGES (VIS.): 2  '
            IMPRES(5,1) = '     ARETES PEAU (INVISIBLES)  : 3  '
            IMPRES(5,2) = '     SURFACE EDGES (INVIS.)    : 3  '
            IMPRES(6,1) = '     SHRINK PEAU (TOUTES FACES): 4  '
            IMPRES(6,2) = '     SHRINKED SURFACE (ALL F.) : 4  '
            IMPRES(7,1) = '     SHRINK PEAU (FACES VUES)  : 5  '
            IMPRES(7,2) = '     SHRINKED SURFACE (SEEN F.): 5  '
            IMPRES(8,1) = '     SHRINK PEAU (F. NON VUES) : 6  '
            IMPRES(8,2) = '     SHRINKED SURFACE(HIDDEN F.): 6  '
            IMPRES(9,1) = '  ** TOUS LES ELEMENTS         : 7  '
            IMPRES(9,2) = '  ** ALL ELEMENTS              : 7  '
            IMPRES(10,1) = '     TOUS LES ELEMENTS SHRINKES: 8 ?'
            IMPRES(10,2) = '     ALL SHRINKED ELEMENTS     : 8 ?'
            WRITE (IMPRIM,1063) (IMPRES(I,ILANG+1),I=1,10)
            NOPMAX = 8
         END IF
         NOPTPR = NOPTRA(1)
         CALL LIBENT(NOPTRA(1))
         NOPTRA(1) = MAX( 0      , NOPTRA(1) )
         NOPTRA(1) = MIN( NOPMAX , NOPTRA(1) )
         IF ( ITRAC .EQ. 2 ) THEN
            IMPRES(1,1) = ' MAILLAGE DEFORME                   '
            IMPRES(1,2) = ' DEFORMED MESH                      '
            IF ( NDIM .EQ. 2 ) THEN
               WRITE (IMPRIM,1060) (IMPRES(I,ILANG+1),I=1,6)
            ELSE
               WRITE (IMPRIM,1063) (IMPRES(I,ILANG+1),I=1,10)
            END IF
            NOPTP2 = NOPTRA(2)
            CALL LIBENT(NOPTRA(2))
            NOPTRA(2) = MAX( 0      , NOPTRA(2) )
            NOPTRA(2) = MIN( NOPMAX , NOPTRA(2) )
         END IF
         IF (NDIM .EQ. 3) THEN
           IF (NOPTPR .LE. 0) NOPTRA(1) = -NOPTRA(1)
           IF (ITRAC .EQ. 2) THEN
              IF (NOPTP2 .LE. 0) NOPTRA(2) = -NOPTRA(2)
           ENDIF
           IF (NOPTRA(3) .EQ. 3 .AND. (NOPTRA(1) .NE.1 .AND.
     +                 NOPTRA(1) .NE. 7)) THEN
              NOPTRA(3) = 2
              CHAINE(1) = ' ATTENTION ON NE PEUT PAS VISUALISER LES '//
     +                    'NOEUDS'
              CHAINE(2) = 'WARNING WE COULD NOT VISUALISE THE NODES'
              WRITE(IMPRIM,6001) CHAINE(ILANG+1)
            ENDIF
         ENDIF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '51' ) THEN
         NOPTRA(1) = - NOPTRA(1)
         NOPTRA(2) = - NOPTRA(2)
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '56' ) THEN
         ALL = .NOT. ALL
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '53' ) THEN
         IMPRES(11,1) = ' CRITERE DE COPLANERITE           ? '
         IMPRES(11,2) = ' COPLANARITY CRITERIUM            ? '
  665    WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( EPS )
         IF ( EPS.LE.0 ) GOTO 665
         INAF2 = 0
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '54' ) THEN
         REMPLI = .NOT.REMPLI
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '55' ) THEN
         IF (NDIM .EQ. 3) THEN
           IF (ABS(NOPTRA(1)) .EQ. 2 .OR. ABS(NOPTRA(1)) .EQ. 3) THEN
            IMPRES(1,1) = ' NOMBRE DE NUMERO SELECTIONNES     '
            IMPRES(1,2) = ' REFERENCE NUMBER                  '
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
         ENDIF
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '88' ) THEN
         IF (CONANC) THEN
            IMPRES(1,1) = ' PREMIER PASSAGE : IMPOSSIBLE       '
            IMPRES(1,2) = ' FIRST TIME      : IMPOSSIBLE      '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            GO TO 5004
         ENDIF
         IMPRES(2,1) = ' ATTENUEE       ----- 1             '
         IMPRES(2,2) = ' LOW            ----- 1             '
         IMPRES(3,1) = ' NORMALE        ----- 2             '
         IMPRES(3,2) = ' NORMAL         ----- 2             '
         IMPRES(4,1) = ' ACCENTUE       ----- 3             '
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
      ELSE IF ( OUINON(1:2) .EQ. '70' ) THEN
         IMPRES(1,1) = ' PAS DE NUMERO : 0                  '
         IMPRES(1,2) = ' NO NUMBER     : 0                  '
         IMPRES(2,1) = ' ELEMENT : 1 - POINT : 2 - NOEUD : 3'
         IMPRES(2,2) = ' ELEMENT : 1 - POINT : 2 - NODE  : 3'
         IF (NDIM .EQ. 2) THEN
           IMPRES(5,1) = ' REFERENCE POINTS   : 6 - NOEUDS : 7'
           IMPRES(5,2) = ' REFERENCE POINTS   : 6 - NODES  : 7'
         ELSE IF (NDIM .EQ. 3) THEN
C
C       EN DIMENSION 3 ON UTILISE GEOM ET ON NE CONNAIT PAS LA
C          NOTION DE NOEUD. VOIR TRC3XX
C
           IF (INNOPO .EQ. 0 .OR. (NOPTRA(1) .NE. 1 .AND.
     +             NOPTRA(1) .NE. 7) ) THEN
             IMPRES(2,1) = ' ELEMENT : 1 - POINT : 2            '
             IMPRES(2,2) = ' ELEMENT : 1 - POINT : 2            '
           ENDIF
           IMPRES(5,1) = ' REFERENCE POINTS   : 6             '
           IMPRES(5,2) = ' REFERENCE POINTS   : 6             '
         ENDIF
         IMPRES(3,1) = ' SOUS-DOMAINE       : 4             '
         IMPRES(3,2) = ' SUB-DOMAIN         : 4             '
         IMPRES(4,1) = ' REFERENCE (TOUTES) : 5             '
         IMPRES(4,2) = ' REFERENCE (ALL)    : 5             '
         IMPRES(6,1) = ' REFERENCE ARETES   : 8             '
         IMPRES(6,2) = ' REFERENCE EDGES    : 8             '
         IMPRES(7,1) = ' REFERENCE ARETES   : 8 - FACES  : 9'
         IMPRES(7,2) = ' REFERENCE EDGES    : 8 - FACES  : 9'
         WRITE (IMPRIM,1120) (IMPRES(I,ILANG+1),I=1,5),
     +                        IMPRES(NDIM+4,ILANG+1)
         CALL LIBENT(NUM)
         IF (NDIM .EQ.3 )THEN
            IF (NUM .EQ. 7) NUM = 6
            IF (NUM .EQ. 3) THEN
              IF (INNOPO .EQ. 0 .OR. (NOPTRA(1) .NE. 1 .AND.
     +         NOPTRA(1) .NE. 7))  NUM = 2
            ENDIF
         ENDIF
         NOPTRA(3) = MIN(NUM,NDIM+6)
         IF ( NUM .GE. 4 ) THEN
            IMPRES(2,1) = '  POUR TOUS NUMEROS  :  0           '
            IMPRES(2,2) = '  FOR ALL NUMBERS    :  0           '
            IMPRES(3,1) = '  DE NUMERO N DONNE  :  N ?         '
            IMPRES(3,2) = '  OF GIVEN NUMBER N  :  N ?         '
            IF ( NUM .NE. 4 ) THEN
               IMPRES(1,1) = ' REFERENCE                          '
               IMPRES(1,2) = ' REFERENCE                          '
            ELSE
               IMPRES(1,1) = ' SOUS-DOMAINE                       '
               IMPRES(1,2) = ' SUB-DOMAIN                         '
            END IF
            WRITE (IMPRIM,1130) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( NOPTRA(4) )
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '80' ) THEN
C        ---   DEFINIR LE TRAIT   ---
         IMPRES(2,1) = ' CONTINU  : 1  --   POINTILLE : 2   '
         IMPRES(2,2) = ' SOLID    : 1  --   DOTTED    : 2   '
         IMPRES(3,1) = ' TIRETE   : 3  --   MIXTE     : 4 ? '
         IMPRES(3,2) = ' DASHED   : 3  --   MIXED     : 4 ? '
         IF ( NOPTRA(1) .NE. 0 ) THEN
            IMPRES(1,1) = ' MAILLAGE INITIAL                   '
            IMPRES(1,2) = ' INITIAL MESH                       '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(5) = ITRAIT - 1
         END IF
         IF ( NOPTRA(2) .NE. 0 ) THEN
            IMPRES(1,1) = ' MAILLAGE DEFORME                   '
            IMPRES(1,2) = ' DEFORMED MESH                      '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(6) = ITRAIT - 1
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '21' ) THEN
  351    CONTINUE
         IMPRES(11,1)=' FICHIER DES DEPLACEMENTS ?   '' ''->QUITTER'
         IMPRES(11,2)=' DISPLACEMENT FILE ?          '' ''->QUIT'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICB)
         LL=LONGG(FICB)
         IF(LL.EQ.0)THEN
           WRITE(IMPRIM,6001)' BLANK NAME: GO BACK TO MAIN CHOICE'
           ITRAC=1
           NOPTRA(2)=0
           GOTO 5004
         ENDIF
         IF ( NFB(NUMBER) .NE. 0 ) CLOSE ( NFB(NUMBER) )
         CALL TRUNIT(NFB(NUMBER))
         CALL OUVRIR(NFB(NUMBER),FICB,'OLD,UNFORMATTED',0,IOSTAT)
         IF ( IOSTAT .NE. 0 ) THEN
            WRITE (IMPRIM,2000) NFB(NUMBER),FICB
            GO TO 351
         END IF
         NOMB(NUMBER) = FICB
         CALL NIVLIB(M,'B   ',NIB(NUMBER),1)
         CALL SDREST(M,'B   ',NFB(NUMBER),NIB(NUMBER),NZB,16,NCB,IAB)
         IAB2 = M( IAB + 8 )
         ND    = M( IAB2 + 8 )
         REWIND (NFB(NUMBER))
         IF ( ND .EQ. 0 ) THEN
C           ---   MAIL ET NDL1 SONT UTILES DANS CE CAS :
            IF ( ILANG .EQ. 1 ) THEN
               WRITE (IMPRIM,6001) ' ND = 0 : TRNOXX DOES NOT RUN '
            ELSE
               WRITE (IMPRIM,6001) ' ND = 0 : TRNOXX NE CONVIENT PAS'
            END IF
            STOP
         END IF
         NOPTRA(2) = 1 
         NOPTRA(6) = 1
         IMOD = 1
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '22' ) THEN
C        ---   LE RAPPORT D'AMPLIFICATION   ---
         IMPRES(11,1) = ' RAPPORT DE DEFORMATION           ? '
         IMPRES(11,2) = ' DEFORMATION RATIO                ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( RAPORT )
         IMOD = 1
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '23' ) THEN
C        ---   CAS D'UN SHRINK    ---
         IF ( NOPTRA(1).EQ.4 .OR. NOPTRA(1).EQ.5 .OR. NOPTRA(1).EQ.6
     +   .OR. NOPTRA(1).EQ.8 ) THEN
            IMPRES(11,1) = ' COEFFICIENT DE SHRINK            ? '
            IMPRES(11,2) = ' SHRINK RATIO                     ? '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBRSP( SHRINK )
            SHRINK = MIN ( .95 , SHRINK )
            SHRINK = MAX ( .25 , SHRINK )
         END IF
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
         CALL LIBENT( NCAS )
         NCAS = MIN ( NCAS,NDSM )
         IMOD = 1
         GO TO 5004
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
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '16' .OR. OUINON(1:2) .EQ. '17'
     +     .OR. OUINON(1:2) .EQ. '18' ) THEN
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
      ELSE
C        ---   MAUVAIS CHOIX :
         IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
         IMPRES(1,2) = ' SELECTION ERROR : RETYPE NUMBER     '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         GO TO 5004
      END IF
C     ---   UNE FENETRE   ---
   45 CONTINUE
      IF ( NDIM .EQ. 3 ) GO TO 451
      CALL INQCUR(FCUR)
      IF ( .NOT. FCUR ) THEN
C        ---   PAS DE GETXY
         CALL REPONT(ILANG,ITEST,' -- ZOOM +                    ')
         IEZOOM = 0
         IF(ITEST)THEN
            IEZOOM = 1
            IMPRES(11,1) = ' EXTREMA      (X,Y MIN  X,Y MAX)   ? '
            WRITE (IMPRIM,6001) IMPRES(11,1)
            CALL LIBRSP(XMIZ(NUMBER))
            CALL LIBRSP(YMIZ(NUMBER))
            CALL LIBRSP(XMAZ(NUMBER))
            CALL LIBRSP(YMAZ(NUMBER))
         END IF
         IDEP   = 1
      END IF
  451 CONTINUE
      NFNOP1 = 0
      NUMNO = NUMBER
      IF (IMOD .EQ. 1 .AND. IPAS .EQ. 2 ) IPAS = 3
      IF ( NINOPO(NUMBER) .GT. 0 ) THEN
C        ------   CAS 2D   ------
         CALL TRNOPO(M,M,M,IPAS,NFNOP1,NINOPO,
     +               NFB,NIB,NOPTRA,SHRINK,RAPORT,NTAB4,NCAS)
      ELSE
C        ------   CAS 3D   ------
         NINOPO(NUMBER) = - NINOPO(NUMBER)
         IF ( LSTERE .NE. 0 ) THEN
            OUVERR = ALPHA(NUMBER,IMA1)
            DISTOR = (PVU(NUMBER,IMA1,1)-OBS(NUMBER,IMA1,1)) ** 2
     +             + (PVU(NUMBER,IMA1,2)-OBS(NUMBER,IMA1,2)) ** 2
     +             + (PVU(NUMBER,IMA1,3)-OBS(NUMBER,IMA1,3)) ** 2
            DISTOR = SQRT(DISTOR)
            DISTOR = DISTOR * TAN(OUVERR) / 50. * FLOAT( LSTERE )
            ISTER = STEREO(.TRUE.,DISTOR)
            IF (ISTER .NE. 0) THEN
              IF (ILANG .EQ. 0) THEN
                 WRITE(IMPRIM,6012)
              ELSE
                 WRITE(IMPRIM,6013)
              ENDIF
            ENDIF
         ELSE
            ISTER = STEREO(.FALSE.,DISTOR)
         ENDIF
         INDNOE = NADCOR(1,NUMBER)
         IADNOE = NADCOR(2,NUMBER)
         CALL TRGEOM(M,M,M,IPAS,NFNOP1,NINOPO,
     +               NFB,NIB,NOPTRA,SHRINK,RAPORT,NTAB4,NCAS,ISELFA,
     +               INDNOE,XM(IADNOE))
         NINOPO(NUMBER) = - NINOPO(NUMBER)
      END IF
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
         CALL TUER('UEON',M)
         DO 55 I=1,NBRESD
            IF ( MODSD(I) .NE. 0 ) THEN
               DO  49 J=1,72
                  IF ( NOMNOP(I)(J:J) .EQ. ' ' )  GO TO 51
   49          CONTINUE
   51          CONTINUE
               LONG = MIN(J-1,68)
               FICNOP = NOMNOP(I)
   53          IF ( ILANG.EQ.1 ) THEN
                  WRITE (IMPRIM,1141) FICNOP(1:LONG)
               ELSE
                  WRITE (IMPRIM,1140) FICNOP(1:LONG)
               END IF
               CALL LIBMAJ(OUINON)
               CALL REPONS(OUINON,ITEST,ISORT)
               IF ( ISORT ) GO TO  53
               IF ( NINOPO(I) .GE. 0 ) THEN
C                 ---   TYPE NOPO :
                  NIVEAU = NINOPO(I)
                  WRITE (OUINON,'(A2,A1,A1)') 'NO',NUMALP(NIVEAU),'%'
                  CALL TROUVE(NTYP,OUINON,IANOPO,L19,NUMC,M)
                  IF ( ITEST ) THEN
C                 ---   SAUVER   ---
                     CALL TRTATA(M(IANOPO),NZNOPO,L19)
                     CALL TRUNIT(NFIC)
   56                IF ( ILANG.EQ.1 ) THEN
                           WRITE (IMPRIM,1001)
                           CALL LIBCAR(NOPNEW)
                     ELSE
                           WRITE (IMPRIM,1000)
                           CALL LIBCAR(NOPNEW)
                     ENDIF
                  IMPRES(11,1) = '  ** SAUVEGARDE SUR LE FICHIER :     '
                  IMPRES(11,2) = '  ** SAVING ON FILE :                '
                     WRITE (IMPRIM,3140) IMPRES(11,ILANG+1),NOPNEW
                     CALL OUVRIR(NFIC,NOPNEW,'NEW,UNFORMATTED',0,
     +                           IOSTAT)
                     IF (IOSTAT.NE.0) GOTO 56
                     CALL SDECRI(M,NFIC,'NOPO',NZNOPO,L19,NMOSDS)
                  ELSE
C                    ---   REMETTRE DANS L'ETAT INITIAL   ---
                     IA4 = M( IANOPO + 14 )
                     L4  = M( IANOPO + 15 )
                     IASAUV = MODSD(I)
                     CALL TRTATA(M(IASAUV),M(IA4),L4)
                  END IF
C                 ---   TUER LE TABLEAU DE SAUVEGARDE   ---
                  WRITE (OUINON,'(A3,A1)') OUINON(1:3),'S'
                  CALL TUER(OUINON,M)
               ELSE
C                 ---   TYPE GEOM :
               END IF
            END IF
   55    CONTINUE
         RETURN
      END IF
      END
