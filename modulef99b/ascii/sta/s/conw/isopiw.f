      SUBROUTINE ISOPIW(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE ISOPIE ( DESSIN DE MAILLAGE 2D )
C  ---       ISOVALEURS , HAUTEUR PIEZOMETRIQUE , POINT MOUILLE
C        POUR APOLLO , TEKTRO , BENSON OU AUTRE ( UTILISE F3D )
C             S.D.E  NOPO B
C  IN :
C  ---
C  M,XM,DM : LE SUPER TABLEAU
C  IPAS    : 1 : PREMIER APPEL
C            2 : NOUVEL APPEL AVEC UNE SD DIFFERENTE
C            3 : NOUVEL APPEL AVEC UN MASQUE DIFFERENT
C            4 : FIN ET SAUVEGARDE EVENTUELLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :   B. MULLER P.L GEORGE E. SALTEL INRIA  1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NCOUP = 7)
      CHARACTER*72 FICMAC(2),NOMNOP(10),FICB,NOMB(10),NOMSD,NOMCOO(10)
     +            ,KINFO*80,CTITRE*256
      CHARACTER*4 OUINON,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1
      LOGICAL ITEST,ISORT,FCUR
      INTEGER PILE
      DIMENSION NOPTRA(8),NOPXXX(8),NZNOPO(19),NZB(16),NFCOOR(10),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),NICOOR(10)
      DIMENSION M(*),XM(*),VALEUR(200),INDIC(200),VALIMP(10)
      INTEGER SPECTR,COLIMP(0:10)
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
      COMMON/ CTRQNO /NUMNO,NUMB,NINOPO,NFCOOR,NICOOR,NFB,NIB,NOPXXX,
     +                NFICBE
C     ******  PILE DES NOMS DES MAIL COOR ET DE B :
      COMMON/ CTRQSD /NOMNOP,NOMB,NOMCOO
C     ******  CONDITIONS D'OBSERVATIONS 3D :
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C     ******  ZOOM 3D :
      COMMON/ COMTGZ /IEZOM1,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
C     ******  CHAMPS ( ISOVALEURS ... ) :
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
C     ******  REIMPRESSION DES VALEURS DE MARQUAGES
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
 2000 FORMAT('  %% ERREUR ISOPIW : MAUVAIS NOM DE FICHIER OU ',
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)
 2001 FORMAT('  %% ERROR ISOPIW : WRONG FILE NAME OR ',
     +       'FILE ',I2,' ALREADY CONNECTED : ',A)
 1000 FORMAT('  ** WARNING ISOPIW : LA S.D B NE CORRESPOND PAS A LA',
     +       ' SOLUTION D''UN PROBLEME DE PIEZOMETRIE')
 1001 FORMAT('  ** WARNING ISOPIW : THE D.S B IS NOT THE SOLUTION OF A',
     +       ' PIEZOMETRIC PROBLEM')
 1002 FORMAT('  %% ERREUR ISOPIW : LA S.D B EST INCONSISTANTE AVEC LA',
     +       ' S.D NOPO')
 1003 FORMAT('  ** ERROR ISOPIW : THE D.S B IS INCONSISTANT WITH THE ',
     +      'D.S NOPO ')
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1080 FORMAT(1X,A,' : '/A/A/A)
 1100 FORMAT('  -- CAS DE CHARGE A DESSINER ( ENTRE 1 ET ',I3,' ) ? ')
 1101 FORMAT('  -- LOAD CASETO PLOT  ( FROM 1 TO ',I3,' )  ? ')
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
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
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NDES   = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      KFLAGM = 0
      SHRINK = .8
      NDSMT  = 1
      NTAB4  = 1
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,8
         NOPTRA(I) = 0
    1 CONTINUE
      NOPTRA(1) = 1
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      LUXE   = 0
      DO 2 I=1,10
         NOMNOP(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
C     ---   INITIALISATIONS POUR UN TRACE D'ISOVALEURS :
         IELEM  = 1
         LINDIC = 1
         IEQUI  = 1
         NEQUI  = 20
         SPECTR = 1
         NDT    = 1
         IPROB  = 0
         IREP   = 0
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
      IF ( KFLAGM .NE. 0 ) THEN
         IMA = PILE(NUMBER)
         IF ( IMA .EQ. 0 .AND. IMOD .EQ. 0 ) THEN
C           ---   PREMIER PASSAGE POUR CETTE S.D.   ---
            IMOD = 1
         END IF
C        ---   ETAT ACTUEL   ---
         NDIM = 2
         NBRESD = MAX( NBRESD,NUMBER )
         WRITE (IMPRIM,6000)
         LONGM = MIN( LEN(FICMAC(1)) + 6 , 72 )
         IMPRES(11,1) = ' | 10 | TYPE DU DESSIN            | '
         IMPRES(11,2) = ' | 10 | PLOT TYPE                 | '
         IMPRES(1,1) = 'MAILLAGE SEUL                       '
         IMPRES(1,2) = 'MESH ONLY                           '
         IMPRES(2,1) = 'MAILLAGE ET ISOVALEURS              '
         IMPRES(2,2) = 'MESH AND ISOVALUES                  '
         ITRAC = NOPTRA(2) + 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITRAC,ILANG+1)
         IMPRES(11,1) = ' | 11 | NUMERO DU PERIPHERIQUE    | '
         IMPRES(11,2) = ' | 11 | DEVICE NUMBER             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1) ,ITERM
         IMPRES(11,1) = ' | 12 | TITRE DU DESSIN          | '
         IMPRES(11,2) = ' | 12 | PLOT TITLE               | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1) ,KINFO('TITRE')
         IMPRES(11,1) = ' | 20 | S.D. NOPO A DESSINER      | '
         IMPRES(11,2) = ' | 20 | D.S. NOPO TO PLOT         | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICMAC(1)(1:LONGM)
         IF ( NOPTRA(2) .NE. 0 ) THEN
            LONGB = MIN( LEN(FICB) + 6 , 72 )
            IMPRES(11,1) = ' | 21 | S.D. B UTILISEE           | '
            IMPRES(11,2) = ' | 21 | S.D. B IN USE             | '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICB(1:LONGB)
            IMPRES(11,1) = ' | 24 | CAS DE CHARGE             | '
            IMPRES(11,2) = ' | 24 | LOAD CASE                 | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NDSMT
            IMPRES(11,1) = ' | 27 | TABLEAU B4 SELECTIONNE    | '
            IMPRES(11,2) = ' | 27 | ARRAY B4 SELECTED         | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NTAB4
            IF (IPROB .EQ. 0) THEN
              IMPRES(11,1) = ' | 28 | PROBLEME CLASSIQUE        | '
              IMPRES(11,2) = ' | 28 | CLASSICAL PROBLEM         | '
              WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
              WRITE(IMPRIM,6000)
            ELSE
              IMPRES(11,1) = ' | 28 | PIEZOMETRIE               | '
              IMPRES(11,2) = ' | 28 | PIEZOMETRIC               | '
              WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
              WRITE(IMPRIM,6000)
              IMPRES(10,1) = ' | 29 | TYPE DES ISOVALEURS       | '
              IMPRES(10,2) = ' | 29 | TYPE OF ISOVALUES         | '
              WRITE (IMPRIM,6009) IMPRES(10,ILANG+1) ,IREP
           ENDIF
         END IF
         IF ( NOPTRA(2) .GE. 1 ) THEN
            CALL IMPISO(NDT,SPECTR,NOPTRA,IEQUI,NEQUI,-1)
         END IF
C         IMA = PILE(NUMBER)
         CALL IMPGEN(IETAI,TAILLE,LUXE,NOPTRA,SHRINK,IELEG,2)
      ELSE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. NOPO   ? '
         IMPRES(11,2) = ' NAME OF THE FILE OF THE D.S. NOPO? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC(1))
         KFLAGM = 0
         GO TO 5003
      END IF
      GO TO 5004
C     ----------------------------------------------------------------
C     ------   VERIFIER SI LES S.D. EXISTENT DEJA   ------------------
C     ----------------------------------------------------------------
 5003 CONTINUE
      DO 14 I=1,NBRESD
         IF ( FICMAC(1) .EQ. NOMNOP(I) ) THEN
C           ---   FICHIER RETROUVE   ---
            KFLAGM = I
            NUMBER = I
            NIVEAU = NINOPO(I)
            IMOD = 0
            GO TO 19
         ELSE
C           ---   FICHIER NOUVEAU    ---
            KFLAGM = 0
         END IF
   14 CONTINUE
   19 CONTINUE
      IF ( KFLAGM .EQ. 0 ) THEN
C        ---   LE FICHIER EST NOUVEAU   ---
         CALL TRUNIT (NFNOPO)
         CALL OUVRIR(NFNOPO,FICMAC(1),'OLD,UNFORMATTED',0,IOSTA1)
         NUMBER = NBRESD + 1
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR ISOPIW : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR ISOPIW : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1),'NOPO'
            STOP
         END IF
         NOMNOP(NUMBER) = FICMAC(1)
        IF (IOSTA1.NE.0  ) THEN
           IF ( ILANG.EQ.1 ) THEN
              WRITE(IMPRIM,2001) NFNOPO,FICMAC(1)
           ELSE
              WRITE(IMPRIM,2000) NFNOPO,FICMAC(1)
           END IF
           CLOSE (NFNOPO)
           NOMNOP(NUMBER) = ' '
           NUMBER = NUMBER - 1
           GO TO 5000
         END IF
C        -- RECHERCHE D'UN NIVEAU LIBRE
         CALL NIVLIB(M,'NOPO',NIVEAU,1)
         NINOPO(NUMBER) = NIVEAU
      ENDIF
      IMPRES(1,1) = '  ** LA S.D.                         '
      IMPRES(1,2) = '  ** THE D.S.                        '
      IMPRES(2,1) = ' , S.D. NUMERO :                     '
      IMPRES(2,2) = ' , D.S. NUMBER :                     '
      IMPRES(3,1) = ' EST RESTAUREE                       '
      IMPRES(3,2) = ' IS RESTORED                         '
      WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),'NOPO',
     +                      IMPRES(2,ILANG+1)(1:17),
     +                      NUMBER,IMPRES(3,ILANG+1)
      NOPTRA(2) = 0
      CALL SDREST(M,'NOPO',NFNOPO,NIVEAU,NZNOPO,19,NCNOPO,IANOPO)
      IAN0 = M( IANOPO + 2 )
      DO 4 K=1,20
C     IFIL DE 1 A 20 REPRESENTE LE COMMON TRAVA1
         IFIL(K) = M( IAN0 + K - 1 )
    4 CONTINUE
      IAN2 = M( IANOPO + 8 )
      NDIM = M( IAN2 )
      IF ( NDIM .EQ. 3 ) THEN
        WRITE(IMPRIM,*) ' %% ERREUR ISOPIW :CAS 3 D NON TRAITE'
        STOP
      END IF
      CLOSE (NFNOPO)
      KFLAGM = NUMBER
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
      IF ( OUINON(1:2) .EQ. '10' ) THEN
         IMPRES(2,1) = ' MAILLAGE   : 0  --  ISOVALEURS : 1 '
         IMPRES(2,2) = ' MESH       : 0  --  ISOVALUES  : 1 '
         IMPRES(1,1) = ' TYPE DE DESSIN '
         IMPRES(1,2) = ' PLOT TYPE      '
  104    WRITE (IMPRIM,1080) (IMPRES(I,ILANG+1),I=1,2)
         CALL LIBENT(NOPTRA(2)) 
         IF ( NOPTRA(2) .EQ. 1 ) THEN
            NOPTRA(1) = 2 
         ELSE
            NOPTRA(1) = 1 
         END IF
         ITRAC = NOPTRA(2)
         IF (ITRAC .GT.1 .OR. ITRAC .LT. 0) GOTO 104
         IF ( ITRAC .NE. 0 ) THEN
            OUINON(1:2) = '21'
            GO TO 5001
         END IF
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
         DO 33 J=1,NBRESD
            IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED :             ',
     +            NOMNOP(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMNOP(J)
            END IF
   33    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. NOPO   ? '
         IMPRES(11,2) = ' NAME OF THE FILE OF THE D.S. NOPO ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC(1))
         GOTO 5003
C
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
   35    IMPRES(1,1) = ' NOPO : 0                         ? '
         IMPRES(2,1) = ' NOPO : 0  -- B : 1               ? '
         KK = 1
         IF ( ITRAC .GT. 0 ) KK = 2
         WRITE (IMPRIM,6001) IMPRES(KK,1)
         CALL LIBENT(ITYP)
         IF ( ITYP .EQ. 0 ) THEN
            TYPESD = 'NOPO'
            NIVEAU = NINOPO(NUMBER)
            NOMSD  = NOMNOP(NUMBER)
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
           CALL CNVOIN(NOMNOP(NUMBER),TYPESD,IOPT,NUMREC,XREC,YREC,ZREC)
         ELSE IF ( ITYP .EQ. 1 ) THEN
            CALL CNVOIB(NOMSD,TYPESD,IOPT,NUMREC)
         END IF
         IF ( IOPT .EQ. 0 ) THEN
   16       CONTINUE
            IF ( ILANG.EQ.1 ) THEN
               CALL REPONT(ILANG,ITEST,' -- END JOB                  ')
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
             IAN4 = M( IADRES + 14 )
             IAN5 = M( IADRES + 17 )
             CALL INFONO(M,IOPT,TYPESD,NIVEAU,M(IAN2),M(IAN4),M(IAN5),
     +                  NUMREC,XREC,YREC,ZREC)
         ELSE IF ( TYPESD .EQ. 'B   ' ) THEN
            IAN2 = M( IADRES + 8  )
            IF ( IOPT.GT. 0 ) THEN
                IAN3 = M( IADRES + 11 )
                IAN4 = M( IADRES + 14 )
                CALL INFOBB(M,IOPT,TYPESD,NIVEAU,M(IAN2),M(IAN3),M(IAN4)
     +                      ,M(IAN4),NUMREC)
            ELSE IF ( IOPT .EQ. - 1 ) THEN
               IAN2 = M(IAB + 8)
               ND = M( IAN2 + 8 )
               IF ( ND .EQ. 0 ) THEN
                  CALL IMB(M,NFIC0,NIB(NUMBER),NUMREC)
               ELSE
                IMPRES(11,1) = ' NOMBRE DE D.L NON CONSTANT STOP  ! '
                IMPRES(11,2) = ' NUMBER OF D.O.F NOT CONSTANT STOP !'
                WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
C
C             STOP
C
                IPAS = 1
                GOTO 46
               END IF
            END IF
         END IF
         GO TO 15
   17    CONTINUE
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '50' ) THEN
         IMPRES(1,1) = 'MAILLAGE                            '
         IMPRES(1,2) = 'MESH                                '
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
C           --- CAS 3D :
            NOPMAX = 8
         END IF
         CALL LIBENT(NOPTRA(1))
         NOPTRA(1) = MAX( 0      , NOPTRA(1) )
         NOPTRA(1) = MIN( NOPMAX , NOPTRA(1) )
         GO TO 5004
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
         IMPRES(3,1) = ' SOUS-DOMAINE       : 4             '
         IMPRES(3,2) = ' SUB-DOMAIN         : 4             '
         IMPRES(4,1) = ' REFERENCE (TOUTES) : 5             '
         IMPRES(4,2) = ' REFERENCE (ALL)    : 5             '
         IMPRES(5,1) = ' REFERENCE POINTS   : 6 - NOEUDS : 7'
         IMPRES(5,2) = ' REFERENCE POINTS   : 6 - NODES  : 7'
         IMPRES(6,1) = ' REFERENCE ARETES   : 8             '
         IMPRES(6,2) = ' REFERENCE EDGES    : 8             '
         IMPRES(7,1) = ' REFERENCE ARETES   : 8 - FACES  : 9'
         IMPRES(7,2) = ' REFERENCE EDGES    : 8 - FACES  : 9'
         WRITE (IMPRIM,1120) (IMPRES(I,ILANG+1),I=1,5),
     +                        IMPRES(NDIM+4,ILANG+1)
         CALL LIBENT(NUM)
         NOPTRA(3) = MIN(NUM,NDIM+6)
         IF ( NDIM .EQ. 2 ) THEN
            IF ( NUM .GE. 4
     +      .OR.  NOPTRA(1) .EQ. 3  ) THEN
               IMPRES(2,1) = '  POUR TOUS NUMEROS  :  0           '
               IMPRES(2,2) = '  FOR ALL NUMBERS    :  0           '
               IMPRES(3,1) = '  DE NUMERO N DONNE  :  N ?         '
               IMPRES(3,2) = '  OF GIVEN NUMBER N  :  N ?         '
               IF ( NUM .NE. 4 ) THEN
                  IMPRES(1,1) = ' REFERENCE                          '
                  IMPRES(1,2) = ' REFERENCE                          '
                  WRITE (IMPRIM,1130) (IMPRES(I,ILANG+1),I=1,3)
               ELSE
                  IMPRES(1,1) = ' SOUS-DOMAINE                       '
                  IMPRES(1,2) = ' SUB-DOMAIN                         '
                  WRITE (IMPRIM,1130) (IMPRES(I,ILANG+1),I=1,3)
               END IF
               CALL LIBENT(NOPTRA(4) )
            END IF
         ELSE
C           ---   CAS 3D :
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '80' ) THEN
C        ---   DEFINIR LE TRAIT   ---
         IMPRES(2,1) = ' CONTINU  : 1  --   POINTILLE : 2   '
         IMPRES(2,2) = ' SOLID    : 1  --   DOTTED    : 2   '
         IMPRES(3,1) = ' TIRETE   : 3  --   MIXTE     : 4 ? '
         IMPRES(3,2) = ' DASHED   : 3  --   MIXED     : 4 ? '
         IF ( NOPTRA(1) .NE. 0 ) THEN
            IMPRES(1,1) = ' MAILLAGE                           '
            IMPRES(1,2) = ' MESH                               '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(5) = ITRAIT - 1
         END IF
         IF ( NOPTRA(2) .GE. 1 ) THEN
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
            WRITE (IMPRIM,2000) NFB(NUMBER),FICB
            GO TO 351
         END IF
         NOMB(NUMBER) = FICB
         CALL NIVLIB(M,'B   ',NIB(NUMBER),1)
         CALL SDREST(M,'B   ',NFB(NUMBER),NIB(NUMBER),NZB,16,NCB,IAB)
         IMOD  = 1
         IREP  = 1
         REWIND (NFB(NUMBER))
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
      ELSE IF ( OUINON(1:2) .EQ. '71' ) THEN
         IF ( NOPTRA(7) .EQ. 0 ) THEN
             NOPTRA(7) = 1
         ELSE
             NOPTRA(7) = 0
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '45' .OR. OUINON(1:2) .EQ. '46' .OR.
     +          OUINON(1:2) .EQ. '25' .OR. OUINON(1:2) .EQ. '71' .OR.
     +          OUINON(1:2) .EQ. '72' .OR. OUINON(1:2) .EQ. '26' .OR.
     +          OUINON(1:2) .EQ. '34' .OR. OUINON(1:2) .EQ. '32' ) THEN
C
C        ACTION SUR LES ISOVALEURS
C
        CALL  VALISO(OUINON,SPECTR,NEQUI,IEQUI,NOPTRA,VALEUR,VALIMP,
     +                  COLIMP,IMOD,NDT,1,-1)
        GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '27' ) THEN
         IMPRES(11,1) = ' NUMERO DU TABLEAU B4 CHOISI      ? '
         IMPRES(11,2) = ' NUMBER OF ARRAY B4 CHOSEN        ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT( NTAB4 )
         IMOD = 1
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '28' ) THEN
        IF (IPROB .EQ. 0) THEN
           IPROB = 1
        ELSE
           IPROB = 0
        ENDIF
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '29' ) THEN
         IMPRES(11,1) = '  TYPE DES ISOVALEURS             ? '
         IMPRES(11,2) = '  CHOICE OF ISOVALUES             ? '
         WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
         IAN2B = M(IAB + 8)
         NOEB  = M(IAN2B + 6)
         M2    = M(IAN2B + 3)
         NB    = M2 / NOEB
         IF (NB .EQ. 1) THEN
           IF (ILANG .EQ. 0 ) THEN
             WRITE(IMPRIM,1000)
           ELSE
             WRITE(IMPRIM,1001)
           ENDIF
           IPROB = 0
         ELSE IF (NB .EQ. 2) THEN
           IMPRES(11,1) = ' CAS D''UNE SOLUTION UNIQUE        ! '
           IMPRES(11,2) = ' IT IS A SINGLE  SOLUTION         ! '
           WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
  100      IMPRES(10,1) = ' PRESSION              : 1          '
           IMPRES(11,1) = ' HAUTEUR PIEZOMETRIQUE : 2          '
           IMPRES(10,2) = ' PRESSURE              : 1          '
           IMPRES(11,2) = ' PIEZOMETRIC HEAD      : 2          '
           WRITE(IMPRIM,6001) IMPRES(10,ILANG+1),IMPRES(11,ILANG+1)
           CALL LIBENT(IREP)
           IF (IREP .GT. 2 .OR. IREP .LT. 1)  GOTO 100
         ELSE IF (NB .EQ. 4) THEN
           IMPRES(11,1) = ' LA SOLUTION N''EST PAS UNIQUE     ! '
           IMPRES(11,2) = ' IT IS NOT A SINGLE  SOLUTION     ! '
           WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
  101      IMPRES(8,1)  = ' PRESSION MIN                   : 1 '
           IMPRES(10,1) = ' PRESSION MAX                   : 3 '
           IMPRES(9,1)  = ' HAUTEUR PIEZOMETRIQUE MIN      : 2 '
           IMPRES(11,1) = ' HAUTEUR PIEZOMETRIQUE MAX      : 4 '
           IMPRES(8,2)  = ' MIN PRESSURE                   : 1 '
           IMPRES(10,2) = ' MAX PRESSURE                   : 3 '
           IMPRES(11,1) = ' MIN PIEZOMETRIC HEAD           : 2 '
           IMPRES(11,1) = ' MAX PIEZOMETRIC HEAD           : 4 '
           WRITE(IMPRIM,6001) (IMPRES(7+I,ILANG+1) ,I = 1 ,4)
           CALL LIBENT(IREP)
           IF (IREP .GT. 4 .OR. IREP .LT. 1) GOTO 101
         ELSE
           IF (ILANG .EQ. 0) THEN
             WRITE(IMPRIM,1002)
           ELSE
             WRITE(IMPRIM,1003)
           ENDIF
           IPAS = 4
           GOTO 46
         ENDIF
         IMOD = 1
         GOTO 5004
C
C CARACTERISTIQUE POUR LES PROBLEMES PIEZOMETRIQUE
C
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
         GO TO 5004
      ELSE
C        ---   MAUVAIS CHOIX :
         IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
         IMPRES(1,2) = ' NOT AVAILABLE CHOICE : TYPE AGAIN   '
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
      NFMAI1 = 0
      NUMNO = NUMBER
      IF (IMOD .EQ. 1 .AND. IPAS .EQ. 2) IPAS = 3
      IF ( NDIM .EQ. 2 ) THEN
C        ------   CAS 2D   ------
         NOPTRA(2) = IREP
         CALL ISOPIE(M,M,M,IPAS,NFMAI1,NINOPO,NFB,NIB,NOPTRA,VALEUR
     +     ,INDIC,SPECTR,VALIMP,COLIMP)
      ELSE
C        ------   CAS 3D   ------
C        !!!!!!!!!!!!!!!!!!!!!!!!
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
         RETURN
      END IF
      END
