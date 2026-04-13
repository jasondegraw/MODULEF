      SUBROUTINE COUP3W(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRISO3 ( DESSIN DE COUPE  D'UNE S.D.B 3D PAR UN PLAN )
C  ---
C        POUR APOLLO , TEKTRO , BENSON OU AUTRE ( UTILISE F3D )
C  IN :
C  ---
C  M,XM,DM : LE SUPER TABLEAU
C  IPAS    : 1 : PREMIER APPEL
C            2 : NOUVEL APPEL AVEC UNE SD DIFFERENTE
C            4 : FIN ET SAUVEGARDE EVENTUELLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL. GEORGE  E. SALTEL INRIA 1986 - 1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 FICMAC,NOMMAI(10),FICB,NOMB(10),NOMCOO(10),NOMSD
      CHARACTER*4 OUINON,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1
      LOGICAL ITEST,ISORT,FCUR
      INTEGER PILE
      DIMENSION NOPTRA(8),NOPXXX(8),NZNOPO(16),NZB(16),DEFCOU(4),
     +          NFB(10),NIMAIL(10),NIB(10),NFCOOR(10),NICOOR(10)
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
C     ******  CHAMPS ( ISOVALEURS ... ) :
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
 2000 FORMAT('  %% ERREUR COUP3W : MAUVAIS NOM DE FICHIER OU ',
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)
 2001 FORMAT('  %% ERROR COUP3W : WRONG FILE NAME OR ',
     +       'FILE ',I2,' ALREADY CONNECTED : ',A)
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1080 FORMAT(1X,A,' : '/A/A/A)
 1100 FORMAT('  -- CAS DE CHARGE A DESSINER ( ENTRE 1 ET ',I3,' ) ? ')
 1101 FORMAT('  -- LOAD CASE TO PLOT ( FROM 1 TO ',I3,' )  ?        ')
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
 3140 FORMAT(A37,A)
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6002 FORMAT(A,I8)
 6006 FORMAT(A,A/1X,78('-'))
 6016 FORMAT(A,A20,A20/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
 6008 FORMAT(A,3(G15.7)/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
 6010 FORMAT(' -- TRACE : 0 ,  ETAT ACTUEL : VOIR , FINIR : FIN ',/
     +       ' --         OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- PLOT  : 0 , CURRENT STATUS : VOIR ,    END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?')
 6012 FORMAT(A,8(I2,3X))
 6013 FORMAT(A18,I4,A18,I4)
 7000 FORMAT('  %% ERREUR COUP3W : NOEUDS ET POINTS NE COINCIDENT PAS')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NDES   = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      NFICBE = 0
      KFLAGM = 0
      KFLAGB = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,8
         NOPTRA(I) = 0
    1 CONTINUE
      NOPTRA(1) = 1
      NOPTRA(2) = 1
      NOPTRA(4) = 0
      NOPTRA(5) = 1
      IELEG  = 1
      IEZOOM = 0
      LUXE   = 0
      DO 2 I=1,10
         NOMMAI(I) = ' '
         NOMCOO(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
C     ---   INITIALISATIONS POUR UN TRACE D'ISOVALEURS :
         NDSMT  = 1
         NTAB4  = 1
         IELEM  = 1
         LINDIC = 1
         IEQUI  = 1
         NEQUI  = 20
         NDT    = 1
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
      IF ( KFLAGM .NE. 0 .AND. KFLAGB .NE. 0 ) THEN
         IMA = PILE(NUMBER)
         IF ( IMA .EQ. 0 .AND. IMOD .EQ. 0 ) THEN
C           ---   PREMIER PASSAGE POUR CETTE S.D.   ---
            IMOD = 1
         END IF
C        ---   ETAT ACTUEL   ---
         NBRESD = MAX( NBRESD,NUMBER )
         WRITE (IMPRIM,6000)
         LONGM = MIN( LEN(FICMAC) + 6 , 72 )
         IMPRES(11,1) = ' |    | TYPE DU DESSIN            | '
         IMPRES(11,2) = ' |    | PLOT TYPE                 | '
         IMPRES(5,1) = 'MAILLAGE ET COUPES D''UNE S.D. B  3D '
         IMPRES(5,2) = 'MESH AND CUT OF A 3D D.S. B         '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(5,ILANG+1)
         IMPRES(11,1) = ' | 20 | S.D. NOPO UTILISEE        | '
         IMPRES(11,2) = ' | 20 | D.S. NOPO IN USE          | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICMAC(1:LONGM)
         LONGB = MIN( LEN(FICB) + 6 , 72 )
         IMPRES(11,1) = ' | 20 | S.D. B UTILISEE           | '
         IMPRES(11,2) = ' | 20 | S.D. B IN USE             | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICB(1:LONGB)
         IMPRES(11,1) = ' | 21 | PLAN : AX+BY+CZ+D=0.      | '
         IMPRES(11,2) = ' | 21 | PLANE : AX+BY+CZ+D=0.     | '
         WRITE ( IMPRES(1,1) , '(G14.5)' ) DEFCOU(1)
         WRITE ( IMPRES(2,1) , '(G14.5)' ) DEFCOU(2)
         WRITE (IMPRIM,6016) IMPRES(11,ILANG+1),IMPRES(1,1),IMPRES(2,1)
         IMPRES(11,1) = ' | 21 |                           | '
         WRITE ( IMPRES(1,1) , '(G14.5)' ) DEFCOU(3)
         WRITE ( IMPRES(2,1) , '(G14.5)' ) DEFCOU(4)
         WRITE (IMPRIM,6016) IMPRES(11,1),IMPRES(1,1),IMPRES(2,1)
         IMPRES(11,1) = ' | 24 | CAS DE CHARGE             | '
         IMPRES(11,2) = ' | 24 | LOAD CASE                 | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NDSMT
         IMPRES(11,1) = ' | 27 | TABLEAU B4 SELECTIONNE    | '
         IMPRES(11,2) = ' | 27 | TABLE B4 IN USE           | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NTAB4
         IMPRES(11,1) = ' | 28 | PAS DE TEMPS A TRACER     | '
         IMPRES(11,2) = ' | 28 | TIMESTEP TO BE USED       | '
         IK = NOPTRA(7)
         IF ( IK .EQ. 0 ) THEN
            IMPRES(1,1) = ' INUTILISE                          '
            IMPRES(1,2) = ' NOT USED                           '
         ELSE
            WRITE ( IMPRES(1,1) ,'(I6)' ) NOPTRA(7)
            WRITE ( IMPRES(1,2) ,'(I6)' ) NOPTRA(7)
         END IF
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         IMPRES(11,1) = ' | 32 | DEGRE DE LIBERTE CHOISI   | '
         IMPRES(11,2) = ' | 32 | D.O.F. IN USE             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NDT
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
         IMPRES(11,1) = ' | 71 | MARQUAGE DES ISOVALEURS   | '
         IMPRES(11,2) = ' | 71 | ISOVALUES ARE POINTED     | '
         IMPRES(1,1)  = ' NON                                '
         IMPRES(1,2)  = ' NO                                 '
         IMPRES(2,1)  = ' OUI                                '
         IMPRES(2,2)  = ' YES                                '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                          IMPRES(NOPTRA(3)+1,ILANG+1)
C         IMA = PILE(NUMBER)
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
         IMPRES(2,1) = 'TRIANGULATION                       '
         IMPRES(2,2) = 'TRIANGULATION                       '
         IMPRES(3,1) = 'CONTOUR GEOMETRIQUE                 '
         IMPRES(3,2) = 'GEOMETRIC BOUNDARY                  '
         IK = NOPTRA(1) + 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IK,ILANG+1)
         IMPRES(11,1) = ' | 51 | SOUS-DOMAINES TRAITES     | '
         IMPRES(11,2) = ' | 51 | SUB-DOMAINS CONSIDERED    | '
         IMPRES(1,1) = 'TOUS                                '
         IMPRES(1,2) = 'ALL                                 '
         IMPRES(2,1) = 'DE NUMEROS DONNES                   '
         IMPRES(2,2) = 'OF GIVEN NUMBER                     '
         IK = NOPTRA(6) + 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IK,ILANG+1)
         IMPRES(11,1) = ' | 52 | SUPERPOSITION             | '
         IMPRES(11,2) = ' | 52 | OVERLAPPING               | '
         IMPRES(1,1) = 'NON                                 '
         IMPRES(1,2) = 'NO                                  '
         IMPRES(2,1) = 'OUI                                 '
         IMPRES(2,2) = 'YES                                 '
         IK = NOPTRA(2) + 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IK,ILANG+1)
         IMPRES(11,1) = ' | 60 | LEGENDE                   | '
         IMPRES(11,2) = ' | 60 | LEGEND                    | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IELEG+1,ILANG+1)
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
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(4)+1,ILANG+1)
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (ISOVAL.) | '
            IMPRES(11,2) = ' | 80 | LINE TYPE (ISOVALUES) | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(5)+1,ILANG+1)
         WRITE (IMPRIM,6000)
      ELSE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. NOPO   ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. NOPO ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC)
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. B      ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. B   ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICB)
         KFLAGM = 0
         KFLAGB = 0
         IMPRES(11,1) = ' EQUATION DU PLAN DE COUPE        ? '
         IMPRES(11,2) = ' EQUATION OF THE CUT PLANE        ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         IMPRES(11,1) = ' AX+BY+CZ+D=0.  A B C D           ? '
         WRITE (IMPRIM,6001) IMPRES(11,1)
         CALL LIBRSP(DEFCOU(1))
         CALL LIBRSP(DEFCOU(2))
         CALL LIBRSP(DEFCOU(3))
         CALL LIBRSP(DEFCOU(4))
         GO TO 5003
      END IF
      GO TO 5004
C     ----------------------------------------------------------------
C     ------   VERIFIER SI LES S.D. EXISTENT DEJA   ------------------
C     ----------------------------------------------------------------
 5003 CONTINUE
      DO 14 I=1,NBRESD
         IF ( FICMAC .EQ. NOMMAI(I) ) THEN
C           ---   FICHIER RETROUVE   ---
            KFLAGM = I
            NUMBER = I
            GO TO 19
         ELSE
C           ---   FICHIER NOUVEAU    ---
            KFLAGM = 0
         END IF
   14 CONTINUE
   19 CONTINUE
      DO 18 I=1,NBRESD
         IF ( FICB .EQ. NOMB(I) ) THEN
C           ---   FICHIER RETROUVE   ---
            KFLAGB = I
            NUMBER = I
            GO TO 20
         ELSE
C           ---   FICHIER NOUVEAU    ---
            KFLAGB = 0
         END IF
   18 CONTINUE
   20 CONTINUE
      IF ( KFLAGM .EQ. 0 ) THEN
C        ---   LE FICHIER EST NOUVEAU   ---
         CALL TRUNIT (NFNOPO)
         CALL OUVRIR(NFNOPO,FICMAC,'OLD,UNFORMATTED',0,IOSTA1)
         NUMBER = NBRESD + 1
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR COUP3W : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR COUP3W : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1),'NOPO'
            STOP
         END IF
         NOMMAI(NUMBER) = FICMAC
      END IF
      IF ( KFLAGB .EQ. 0 ) THEN
         CALL TRUNIT (NFBO)
         CALL OUVRIR(NFBO,FICB,'OLD,UNFORMATTED',0,IOSTA2)
         NUMBER = NBRESD + 1
         NFB(NUMBER) = NFBO
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR COUP3W : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR COUP3W : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1),'B   '
            STOP
         END IF
         NOMB(NUMBER) = FICB
      END IF
      IF (IOSTA1.NE.0 .OR. IOSTA2.NE. 0 ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE(IMPRIM,2001) NFNOPO,FICMAC
            WRITE(IMPRIM,2001) NFBO,FICB
         ELSE
            WRITE(IMPRIM,2000) NFNOPO,FICMAC
            WRITE(IMPRIM,2000) NFBO,FICB
         END IF
         CLOSE (NFBO)
         CLOSE (NFNOPO)
         NOMMAI(NUMBER) = ' '
         NOMB(NUMBER) = ' '
         NUMBER = NUMBER - 1
         GO TO 5000
      END IF
C        -- RECHERCHE D'UN NIVEAU LIBRE
      CALL NIVLIB(M,'NOPO',NIVEAU,1)
      CALL SDLEC2(M,NFNOPO,'XTAB',IATAB,LTAB,TYPESD,NTAB,NIVSD)
      IMPRES(1,1) = '  ** LA S.D.                         '
      IMPRES(1,2) = '  ** THE D.S.                        '
      IMPRES(2,1) = ' , S.D. NUMERO :                     '
      IMPRES(2,2) = ' , D.S. NUMBER :                     '
      IMPRES(3,1) = ' EST RESTAUREE                       '
      IMPRES(3,2) = ' IS RESTORED                         '
      WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),TYPESD,
     +                      IMPRES(2,ILANG+1)(1:17),
     +                      NUMBER,IMPRES(3,ILANG+1)
      CALL SDREST(M,'NOPO',NFNOPO,NIVEAU,NZNOPO,19,NCNOPO,IANOPO)
      NIMAIL(NUMBER) = NIVEAU
      IAN2 = M( IANOPO + 8 )
      NDIM = M( IAN2 )
C
C     ON NE SAIT VISUALISER QU'UNE S.D DE TYPE P1
C       TEST SI NOEUDS = POINTS
      NCOPNP = M(IAN2 + 3)
      IF (NCOPNP .NE. 1) THEN
        WRITE(IMPRIM,7000)
        CALL ARRET(7000)
      ENDIF
      IF ( NDIM .EQ. 2 ) THEN
         PRINT *,' CAS 2D !!! UTILISEZ TRMCXX '
      END IF
      CLOSE (NFNOPO)
      KFLAGM = NUMBER
C     -- RECHERCHE D'UN NIVEAU LIBRE
      CALL NIVLIB(M,'B   ',NIVEAU,1)
      CALL SDLEC2(M,NFBO,'XTAB',IATAB,LTAB,TYPESD,NTAB,NIVSD)
      WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),TYPESD,
     +                      IMPRES(2,ILANG+1)(1:17),
     +                      NUMBER,IMPRES(3,ILANG+1)
      CALL SDREST(M,'B   ',NFBO,NIVEAU,NZB,16,NCB,IAB)
      NIB(NUMBER) = NIVEAU
      KFLAGB = NUMBER
      IF ( TYPESD .NE. 'NOPO' .AND. TYPESD .NE. 'B' ) THEN
         IMPRES(11,1) = ' %% ERREUR COUP3W : TYPE DE S.D. :  '
         IMPRES(11,2) = ' %% ERROR COUP3W : BAD D.S. TYPE :  '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1),TYPESD
         CLOSE (NFNOPO)
         CLOSE (NFB(NUMBER))
         NOMMAI(NUMBER) = ' '
         NOMB(NUMBER) = ' '
         NUMBER = NUMBER - 1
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
      ELSE IF  ( OUINON(1:1) .EQ. 'E' .OR. OUINON(1:1) .EQ. 'F' ) THEN
         IPAS= 4
         CALL ENDDEV(ABS(ITERM))
         GOTO 46
      END IF
C      IMA  = PILE(NUMBER)
C      IMA  = IMA + 1
C      IF ( IMA .GT. 5 ) IMA = 1
      IF ( OUINON(1:2) .EQ. '20' ) THEN
         DO 33 J=1,NBRESD
            IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED :             ',
     +            NOMMAI(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMMAI(J)
            END IF
   33    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. NOPO   ? '
         IMPRES(11,2) = ' NAME OF THE FILE OF THE D.S. NOPO ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC)
C
         DO 34 J=1,NBRESD
            IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED :             ',
     +            NOMB(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMB(J)
            END IF
   34    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. B   ? '
         IMPRES(11,2) = ' NAME OF THE FILE OF THE D.S. B ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICB)
         GO TO 5003
      ELSE IF ( OUINON(1:2) .EQ. '21' ) THEN
         IMPRES(11,1) = ' EQUATION DU PLAN DE COUPE        ? '
         IMPRES(11,2) = ' EQUATION OF THE CUT PLANE        ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         IMPRES(11,1) = ' AX+BY+CZ+D=0.  A B C D   S        ? '
         WRITE (IMPRIM,6001) IMPRES(11,1)
         CALL LIBRSP(DEFCOU(1))
         CALL LIBRSP(DEFCOU(2))
         CALL LIBRSP(DEFCOU(3))
         CALL LIBRSP(DEFCOU(4))
         IMOD = 1
         GO TO 5000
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
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '40' ) THEN
          IF ( LUXE .EQ. 0 ) THEN
             LUXE = 1
          ELSE
             LUXE = 0
          END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '31' ) THEN
   35    IMPRES(1,1) = ' NOPO : 0 -- B    : 1             ? '
         WRITE (IMPRIM,6001) IMPRES(1,1)
         CALL LIBENT(ITYP)
         IF ( ITYP .EQ. 0 ) THEN
            TYPESD = 'NOPO'
            NIVEAU = NIMAIL(NUMBER)
            NOMSD  = NOMMAI(NUMBER)
            WRITE (OUINON,'(A2,A1,A1)') 'NO',NUMALP(NIVEAU),'%'
         ELSE IF ( ITYP .EQ. 1 ) THEN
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
            CALL CNVOIN(NOMSD,TYPESD,IOPT,NUMREC,XREC,YREC,ZREC)
         ELSE IF ( ITYP .EQ. 1 ) THEN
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
         IF ( TYPESD .EQ. 'NOPO' ) THEN
             IAN2 = M( IADRES + 8  )
             IAN3 = M( IADRES + 11 )
             IAN4 = M( IADRES + 14 )
             IAN5 = M( IADRES + 17 )
             CALL INFONO(M,IOPT,TYPESD,M(IAN2),M(IAN3),M(IAN4),
     +                   M(IAN5),NUMREC,XREC,YREC,ZREC)
         ELSE IF ( TYPESD .EQ. 'B   ' ) THEN
            IAN2 = M( IADRES + 8  )
            IF ( IOPT.GT. 0 ) THEN
                IAN3 = M( IADRES + 11 )
                IAN4 = M( IADRES + 14 )
                CALL INFOBB(M,IOPT,TYPESD,NIVEAU,M(IAN2),M(IAN3),
     +                      M(IAN4),M(IAN4),NUMREC)
            ELSE IF ( IOPT .EQ. - 1 ) THEN
               ND = M( IAN2 + 8 )
               IF ( ND .NE. 0 ) THEN
                  CALL IMB(M,NFIC0,NIB(NUMBER),NUMREC)
               ELSE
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
         IMPRES(2,1) = '     RIEN                    : 0    '
         IMPRES(2,2) = '     NOTHING                 : 0    '
         IMPRES(3,1) = '     TRIANGULATION           : 1    '
         IMPRES(3,2) = '     TRIANGULATION           : 1    '
         IMPRES(4,1) = '     CONTOUR GEOMETRIQUE     : 2    '
         IMPRES(4,2) = '     GEOMETRIC BOUNDARY      : 2    '
         WRITE (IMPRIM,1060) (IMPRES(I,ILANG+1),I=1,4)
         NOPMAX = 2
         CALL LIBENT(NOPTRA(1))
         NOPTRA(1) = MAX( 0      , NOPTRA(1) )
         NOPTRA(1) = MIN( NOPMAX , NOPTRA(1) )
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '51' ) THEN
         IF ( NOPTRA(6) .EQ. 0 ) THEN
            IMPRES(3,1) = ' NOMBRE DE SOUS-DOMAINES A TRAITER ?'
            IMPRES(3,2) = ' NUMBER OF SUB-DOMAINS TO CONSIDER ?'
            WRITE (IMPRIM,1060) IMPRES(3,ILANG+1)
            CALL LIBENT( NOPTRA(6) )
            IMPRES(3,1) = ' LEUR NUMERO                      ? '
            IMPRES(3,2) = ' THEIR NUMBERS                    ? '
            WRITE (IMPRIM,1060) IMPRES(3,ILANG+1)
            DO 61 J=1,NOPTRA(6)
               CALL LIBENT( INDIC(J) )
   61       CONTINUE
         ELSE
            NOPTRA(6) = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '52' ) THEN
         IF ( NOPTRA(2) .EQ. 0 ) THEN
             NOPTRA(2) = 1
         ELSE
             NOPTRA(2) = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '60' ) THEN
        IF ( IELEG .EQ. 0 ) THEN
            IELEG = 1
         ELSE
            IELEG = 0
         END IF
         GO TO 5000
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
            NOPTRA(4) = ITRAIT - 1
         END IF
         IMPRES(1,1) = ' ISOVALEURS                         '
         IMPRES(1,2) = ' ISOVALUES                          '
         WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
         CALL LIBENT( ITRAIT )
         IF ( ITRAIT .GT. 4 ) ITRAIT = 1
         IF ( ITRAIT .LT. 1 ) ITRAIT = 1
         NOPTRA(5) = ITRAIT - 1
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '25' ) THEN
         IMPRES(11,1) = ' NOMBRE D''ISOVALEURS              ? '
         IMPRES(11,2) = ' NUMBER OF ISOVALUES              ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT( NEQUI )
         NEQUI = MIN ( NEQUI,200 )
         NEQUI = MAX ( NEQUI,2   )
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '71' ) THEN
         IF ( NOPTRA(3) .EQ. 0 ) THEN
             NOPTRA(3) = 1
         ELSE
             NOPTRA(3) = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '26' ) THEN
         IMPRES(2,1) = ' DE MIN A MAX : 1  --  DONNEES : 2  '
         IMPRES(2,2) = ' FROM MIN TO MAX : 1 --  GIVEN : 2  '
         IMPRES(3,1) = ' ENTRE 2 VALEURS : 3               ?'
         IMPRES(3,2) = ' BETWEEN 2 VALUES : 3              ?'
         IMPRES(1,1) = ' CHOIX DES COURBES                  '
         IMPRES(1,2) = ' CHOICE OF THE CURVES               '
         WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
         CALL LIBENT( IEQUI )
         IEQUI = MIN ( IEQUI,3   )
         IEQUI = MAX ( IEQUI,1   )
         IF ( IEQUI .EQ. 2 ) THEN
            WRITE ( IMPRES(1,1) , '(A12,I6,A12)' ) ' DONNEZ LES ',NEQUI,
     +            ' VALEURS ? '
            WRITE ( IMPRES(1,2) , '(A12,I6,A12)' ) ' GIVE THE   ',NEQUI,
     +            ' VALUES  ? '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            DO 51 J=1,NEQUI
               CALL LIBRSP( VALEUR(J) )
   51       CONTINUE
         ELSE IF ( IEQUI .EQ. 3 ) THEN
            NBRE = 2
            WRITE ( IMPRES(1,1) , '(A12,I6,A12)' ) ' DONNEZ LES ',NBRE,
     +            ' EXTREMA ? '
            WRITE ( IMPRES(1,2) , '(A12,I6,A12)' ) ' GIVE THE   ',NBRE,
     +            ' EXTREMA ? '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            CALL LIBRSP( VAL1 )
            CALL LIBRSP( VAL2 )
            VALEUR(1) = MIN ( VAL1,VAL2 )
            VALEUR(2) = MAX ( VAL1,VAL2 )
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '27' ) THEN
         IMPRES(11,1) = ' NUMERO DU TABLEAU B4 CHOISI      ? '
         IMPRES(11,2) = ' NUMBER OF ARRAY B4 CHOSEN        ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT( NTAB4 )
         IMOD = 1
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '32' ) THEN
         IMPRES(11,1) = ' NUMERO DU DEGRE DE LIBERTE CHOISI ?'
         IMPRES(11,2) = ' NUMBER OF D.O.F. CHOSEN           ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT ( NDT )
         IMOD = 1
         GO TO 5000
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
         GO TO 5000
      ELSE
C        ---   MAUVAIS CHOIX :
         IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
         IMPRES(1,2) = ' NOT AVAILABLE CHOICE : TYPE AGAIN   '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         GO TO 5000
      END IF
C     ---   UNE FENETRE   ---
   45 CONTINUE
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
      NFNOPO = 0
      NFBO = NFB(NUMBER)
      NUMNO = NUMBER
      CALL TRISO3(M,M,IPAS,NFNOPO,NIMAIL(NUMBER),NFBO,NIB(NUMBER),
     +            DEFCOU,NOPTRA,IEQUI,NEQUI,VALEUR,INDIC)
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
         IF ( NFICBE .NE. 0 ) CLOSE (NFICBE)
         RETURN
      END IF
      END
