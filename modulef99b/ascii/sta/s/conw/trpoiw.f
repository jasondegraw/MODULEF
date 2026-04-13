      SUBROUTINE TRPOIW(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRPOIN ( DESSIN DES POINTS CARACTERISTIQUES 2D )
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
C                G. ARNAUD           LET POITIERS  1991
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      CHARACTER*4 OUINON,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1,CAR*1
      LOGICAL ITEST,ISORT,FCUR
      INTEGER PILE
      DIMENSION NZNOPO(19),NZGEOM(25),NZB(16),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10)
      DIMENSION M(*),XM(*)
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
      COMMON/ CTRQNO /NUMNO,NUMB,NINOPO,NFCOOR,NICOOR,NFB,NIB,NOPXXX(8),
     +                NFICBE
C     ******  PILE DES NOMS DES NOPO ET DE B :
      COMMON/ CTRQSD /NOMNOP,NOMB,NOMCOO
C     ******  CONDITIONS D'OBSERVATIONS 3D :
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C     ******  ZOOM 3D :
      COMMON/ COMTGZ /IEZOM1,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
C
 2000 FORMAT('  %% ERREUR TRPOIW : MAUVAIS NOM DE FICHIER OU ',
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)
 2001 FORMAT('  %% ERROR TRPOIW : WRONG NAME OF THE FILE OR ',
     +       'FILE ',I2,' ALREADY CONNECTED : ',A)
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1100 FORMAT('  -- CAS DE CHARGE A DESSINER ( ENTRE 1 ET ',I3,' ) ? ')
 1101 FORMAT('  -- LOAD CASE TO PLOT ( FROM 1 TO ',I3,' )  ?        ')
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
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
 6011 FORMAT(' -- PLOT  : 0 , CURRENT STATUS : VOIR , END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NDES   = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      NFICBE = 0
      KFLAG  = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      NOPTRA = 1
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      LUXE   = 0
      DO 2 I=1,10
         NOMNOP(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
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
C             ------  ETAT OU RECHERCHE DU FICHIER     ------
C             -----------------------------------------------
C     ----------------------------------------------------------------
 5000 CONTINUE
      IF ( KFLAG .NE. 0 ) THEN
         IMA = PILE(NUMBER)
         IF ( IMA .EQ. 0 .AND. IMOD .EQ. 0 ) THEN
C           ---   PREMIER PASSAGE POUR CETTE S.D.   ---
            IMOD = 1
         END IF
C        ---   ETAT ACTUEL   ---
         NDIM = 2
         NBRESD = MAX( NBRESD,NUMBER )
         WRITE (IMPRIM,6000)
         LONGN = MIN( LEN(FICNOP) + 6 , 72 )
         IMPRES(11,1) = ' | 10 | TYPE DU DESSIN            | '
         IMPRES(11,2) = ' | 10 | PLOT TYPE                 | '
         IMPRES(1,1) = 'POINTS CARACTERISTIQUES             '
         IMPRES(1,2) = 'CHARACTERISTIC POINTS               '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         IMPRES(11,1) = ' | 11 | NUMERO DU PERIPHERIQUE    | '
         IMPRES(11,2) = ' | 11 | DEVICE NUMBER             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1) ,ITERM
         IMPRES(11,1) = ' | 20 | FICHIER DE DONNEES        | '
         IMPRES(11,2) = ' | 20 | DATA FILE                 | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICNOP(1:LONGN)
C         IMA = PILE(NUMBER)   OPTIM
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
         IMPRES(1,1) = 'POINTS ( SYMBOLE )                  '
         IMPRES(1,2) = 'POINTS ( SYMBOL )                   '
         IMPRES(2,1) = 'POINTS ( AVEC LEURS NUMEROS )       '
         IMPRES(2,2) = 'POINTS ( WITH NUMBERS )             '
         IMPRES(3,1) = 'POINTS ( AVEC LEUR REFERENCE )      '
         IMPRES(3,2) = 'POINTS ( WITH REFERENCE NUMBER )    '
         IMPRES(4,1) = 'LIGNES                              '
         IMPRES(4,2) = 'LINES                               '
         IMPRES(5,1) = 'LIGNES ( AVEC LEURS NUMEROS )       '
         IMPRES(5,2) = 'LINES  ( WITH NUMBERS )             '
         IMPRES(6,1) = 'LIGNES ( AVEC LEUR REFERENCE )      '
         IMPRES(6,2) = 'LINES  ( WITH REFERENCE NUMBER )    '
         IMPRES(7,1) = 'LIGNES ET POINTS                    '
         IMPRES(7,2) = 'POINTS AND LINES                    '
         IMPRES(8,1) = 'LIGNES ET POINTS ( NUMERO )         '
         IMPRES(8,2) = 'LINES AND POINTS ( NUMBERS )        '
         IMPRES(9,1) = 'LIGNES ET POINTS ( REFERENCES )     '
         IMPRES(9,2) = 'LINES AND POINTS ( REFERENCES )     '
C         WRITE (IMPRIM,1120) (IMPRES(I,ILANG+1),I=1,9)
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA,ILANG+1)
         IMPRES(11,1) = ' | 60 | LEGENDE                   | '
         IMPRES(11,2) = ' | 60 | LEGEND                    | '
         IMPRES(1,1) = 'NON                                 '
         IMPRES(1,2) = 'NO                                  '
         IMPRES(2,1) = 'OUI                                 '
         IMPRES(2,2) = 'YES                                 '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IELEG+1,ILANG+1)
         WRITE (IMPRIM,6000)
      ELSE
         IMPRES(11,1) = ' NOM DU FICHIER DE DONNEES        ? '
         IMPRES(11,2) = ' NAME OF DATA FILE                ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICNOP)
         KFLAG = 0
         GO TO 5003
      END IF
      GO TO 5004
C     ----------------------------------------------------------------
C     ------   VERIFIER SI LA B.D. EXISTE DEJA   ---------------------
C     ----------------------------------------------------------------
 5003 CONTINUE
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
         CALL OUVRIR(NFNOPO,FICNOP,'OLD,FORMATTED',0,IOSTAT)
         NUMBER = NBRESD + 1
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR TRPOIW : 10 FICHIERS MAXI'
            IMPRES(11,2) = ' %% ERROR TRPOIW : 10 FILES AT MOST '
            TYPESD = 'DATA'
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
         KFLAG = NUMBER
         NFB(NUMBER) = NFNOPO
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
      CAR = OUINON(1:1)
 5001 CONTINUE
      IF ( CAR .EQ. '0' ) THEN
         IF ( IMOD .EQ. 0 ) IDEP = 0
         IF ( PILE(NUMBER) .EQ. 0 ) IDEP = 1
         GO TO 45
      ELSE IF  ( CAR .EQ. 'S' .OR. CAR .EQ. 'V') THEN
         GOTO 5000
      ELSE IF  ( CAR .EQ. 'E' .OR. CAR .EQ. 'F') THEN
         IPAS= 4
         CALL ENDDEV(ABS(ITERM))
         GOTO 46
      END IF
      IMA  = PILE(NUMBER)
      IMA  = IMA + 1
C      IF ( IMA .GT. 5 ) IMA = 1    OPTIM
      IF ( OUINON(1:2) .EQ. '10' ) THEN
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
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED :             ',
     +            NOMNOP(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMNOP(J)
            END IF
   33    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE DONNEES        ? '
         IMPRES(11,2) = ' NAME OF DATA FILE                ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICNOP)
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
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '40' ) THEN
          IF ( LUXE .EQ. 0 ) THEN
             LUXE = 1
          ELSE
             LUXE = 0
          END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '50' ) THEN
         IMPRES(1,1) = ' POINTS ( SYMBOLE )              : 1'
         IMPRES(1,2) = ' POINTS ( SYMBOL )               : 1'
         IMPRES(2,1) = ' POINTS ( AVEC LEURS NUMEROS )   : 2'
         IMPRES(2,2) = ' POINTS ( WITH NUMBERS )         : 2'
         IMPRES(3,1) = ' POINTS ( AVEC LEUR REFERENCE )  : 3'
         IMPRES(3,2) = ' POINTS ( WITH REFERENCE NUMBER ): 3'
         IMPRES(4,1) = ' LIGNES                          : 4'
         IMPRES(4,2) = ' LINES                           : 4'
         IMPRES(5,1) = ' LIGNES ( AVEC LEURS NUMEROS )   : 5'
         IMPRES(5,2) = ' LINES  ( WITH NUMBERS )         : 5'
         IMPRES(6,1) = ' LIGNES ( AVEC LEUR REFERENCE )  : 6'
         IMPRES(6,2) = ' LINES  ( WITH REFERENCE NUMBER ): 6'
         IMPRES(7,1) = ' LIGNES ET POINTS                : 7'
         IMPRES(7,2) = ' LINES AND POINTS                : 7'
         IMPRES(8,1) = ' LIGNES ET POINTS ( NUMERO )     : 8'
         IMPRES(8,2) = ' LINES AND POINTS ( NUMBER )     : 8'
         IMPRES(9,1) = ' LIGNES ET POINTS ( REFERENCES ) : 9'
         IMPRES(9,2) = ' LINES AND POINTS ( REFERENCES ) : 9'
         WRITE (IMPRIM,1120) (IMPRES(I,ILANG+1),I=1,9)
         CALL LIBENT(NOPTRA)
         NOPMAX = 9
         NOPTRA = MAX( 1      , NOPTRA )
         NOPTRA = MIN( NOPMAX , NOPTRA )
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '60' ) THEN
        IF ( IELEG .EQ. 0 ) THEN
            IELEG = 1
         ELSE
            IELEG = 0
         END IF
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
      NUMNO = NUMBER
      NFNOP1 = NFB(NUMBER)
C     --------------------------------------------
      CALL TRPOIN(M,M,IPAS,NFNOP1,NOPTRA)
C     ------   NOUVEAU TRACE    ------
   46 CONTINUE
      IF ( IPAS .NE. 4 ) THEN
         GO TO 3
      ELSE
C        ----------------------------------------------
C        ------   FIN                            ------
C        ----------------------------------------------
         DO 47 I=1,10
            IF ( NFB(I) .NE. 0 ) CLOSE (NFB(I))
   47    CONTINUE
         IF ( NFICBE .NE. 0 ) CLOSE (NFICBE)
      END IF
      END
