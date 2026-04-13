      SUBROUTINE TRPROW(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRAKOU ( DESSIN DE PROFIL DE MATRICE )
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
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      CHARACTER*4 OUINON,NOMT,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1
      CHARACTER*30 LEGX,LEGY,LEGCUR
      LOGICAL ITEST,ISORT,FCUR
      INTEGER PILE
      DIMENSION IADX(20),IADY(20),LEXY(20),NP1(20)
      DIMENSION NOPTRA(8),NZMUA(19),NZAMAT(22),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10)
      DIMENSION M(*),XM(*)
      DOUBLE PRECISION DM(*)
C     ******  COMMONS PROPRES A TRAKOU   ******
      COMMON/ LEGEN2 /LEGX(10),LEGY(10),LEGCUR(20,10)
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
      COMMON /TRCARA /ICOUL(20),ITRAIT(20),ITYPE(20),ISYMB(20),
     +                ITAIL(20),IEPAI(20)
C     ******  UTILITAIRES :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING
C     ******   OBJET :
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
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
C
 2000 FORMAT('  %% ERREUR TRACOW : MAUVAIS NOM DE FICHIER OU ',
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)
 2001 FORMAT('  %% ERROR TRACOW : WRONG NAME OF THE FILE OR ',
     +       'FILE ',I2,' ALREADY CONNECTED : ',A)
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
 3140 FORMAT(A37,A)
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6002 FORMAT(A)
 6004 FORMAT(A,2(G15.7)/1X,78('-'))
 6005 FORMAT(A,I6)
 6006 FORMAT(A,A/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
 6008 FORMAT(A,3(G15.7)/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
 6010 FORMAT(' -- TRACE : 0 ,  ETAT ACTUEL : VOIR , FINIR : FIN ',/
     +       ' --         OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- PLOT  : 0 , CURRENT STATUS : VIEW ,    END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NDES   = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      KFLAG  = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,8
         NOPTRA(I) = 0
    1 CONTINUE
      NOPTRA(1) = 1
      NOPTRA(2) = 1
      NOPTRA(3) = 1
      DO 2 I=1,20
         NOMNOP(I) = ' '
         LEGX(I)   = ' '
         LEGY(I)   = ' '
         PILE(I)   = 0
         ICOUL(I)  = I
         ITRAIT(I) = I
         ITYPE(I)  = 1 
         ISYMB(I)  = 1  
         ITAIL(I)  = 0 
         IEPAI(I)  = 1
         DO 2 J=1,10
            LEGCUR(I,J) = ' '
    2 CONTINUE
C     ---   TYPE DU TERMINAL ( PREMIER PASSAGE ) :
      ITERM = 0
      CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
      IETAI = 0
      IELEG  = 1
      IEZOOM = 0
      LUXE   = 0
C     ---   INITIALISATIONS POUR LES AXES   ---
      IDEFGR = 0
      CALL DEFGRA
      IFORMX = -1
      IFORMY = -1
C
    3 CONTINUE
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IDEP   = 1
      IMOD   = 0
C     ----------------------------------------------------------------
C             -----------------------------------------------
C             ------  ETAT OU RECHERCHE DU FICHIER    ------
C             -----------------------------------------------
C     ----------------------------------------------------------------
 5000 CONTINUE
      IF ( KFLAG .NE. 0 ) THEN
         IMA = PILE(NUMBER)
         IF ( IMA .EQ. 0 .AND. IMOD .EQ. 0 ) THEN
C           ---   PREMIER PASSAGE POUR CE FICHIER   ---
            IMOD = 1
         END IF
C        ---   ETAT ACTUEL   ---
         NBRESD = MAX( NBRESD,NUMBER )
         WRITE (IMPRIM,6000)
         LONGN = MIN( LEN(FICNOP) + 6 , 72 )
         IMPRES(11,1) = ' | 11 | NUMERO DU PERIPHERIQUE    | '
         IMPRES(11,2) = ' | 11 | DEVICE NUMBER             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1) ,ITERM
         IMPRES(11,1) = ' | 20 | FICHIER CONTENANT LA S.D. | '
         IMPRES(11,2) = ' | 20 | FILE CONTAINING THE D.S.  | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICNOP(1:LONGN)
C         IMA = PILE(NUMBER)    OPTIM
         IMPRES(1,1) = ' |    | EXTREMA DES LIGNES        | '
         IMPRES(1,2) = ' |    | LINES''S EXTREMA           | '
         IMPRES(2,1) = ' | 21 | EXTREMA SUR L''AXE DES X   | '
         IMPRES(2,2) = ' | 21 | EXTREMA FOR X AXIS        | '
         IMPRES(3,1) = ' |    | EXTREMA DES COLONNES      | '
         IMPRES(3,2) = ' |    | EXTREMA OF COLUMNS        | '
         IMPRES(4,1) = ' | 21 | EXTREMA SUR L''AXE DES Y   | '
         IMPRES(4,2) = ' | 21 | EXTREMA FOR Y AXIS        | '
         WRITE (IMPRIM,6004) IMPRES(1,ILANG+1),XMIO(NUMBER),XMAO(NUMBER)
         WRITE (IMPRIM,6004) IMPRES(2,ILANG+1),XMIZ(6),XMAZ(6)
         WRITE (IMPRIM,6004) IMPRES(3,ILANG+1),YMIO(NUMBER),YMAO(NUMBER)
         WRITE (IMPRIM,6004) IMPRES(4,ILANG+1),YMIZ(6),YMAZ(6)
         IMPRES(11,1) = ' | 30 | TAILLE DU DESSIN          | '
         IMPRES(11,2) = ' | 30 | PLOT SIZE                 | '
         IF ( IETAI .EQ. 0 ) THEN
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'AUTO'
         ELSE
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),TAILLE
         END IF
         IMPRES(11,1) = ' | 40 | SYMBOLES UTILISES         | '
         IMPRES(11,2) = ' | 40 | SYMBOLS USED              | '
         IF ( LUXE .EQ. 0 ) THEN 
            ISYMB(1) = 1
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'CROIX'
         ELSE
            ISYMB(1) = 4
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'CARRE'
         END IF
         IMPRES(11,1) = ' | 60 | LEGENDE GENERALE          | '
         IMPRES(11,2) = ' | 60 | GENERAL LEGEND            | '
         IMPRES(1,1) = 'NON                                 '
         IMPRES(1,2) = 'NO                                  '
         IMPRES(2,1) = 'OUI                                 '
         IMPRES(2,2) = 'YES                                 '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IELEG+1,ILANG+1)
         IF ( ILANG .EQ. 0 ) THEN
            LEGX(NUMBER) = 'COLONNE '
            LEGY(NUMBER) = 'LIGNE   '
         ELSE
            LEGX(NUMBER) = 'COLUMN '
            LEGY(NUMBER) = 'ROW    '
         END IF
         IMPRES(11,1) = ' | 81 | EPAISSEUR DES TRAITS      | '
         IMPRES(11,2) = ' | 81 | LINE THICKNESS            | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NOPTRA(2)
      ELSE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D.        ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING THE D.S. ? '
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
            IMPRES(11,1) = ' %% ERREUR TRACOW : 10 B.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRACOW : 10 DATA AT MOST  '
            WRITE (IMPRIM,6002) IMPRES(11,ILANG+1)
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
C        ---   LIRE LE FICHIER   ---
         CALL NIVLIB(M,'AMAT',NIVEAU,1)
         CALL SDLEC2(M,NFNOPO,'XTAB',IATAB,LTAB,TYPESD,NTAB,NIVSD)
         IMPRES(1,1) = '  ** LA S.D.                         '
         IMPRES(1,2) = '  ** THE D.S.                        '
         IMPRES(2,1) = ' , MATRICE :                         '
         IMPRES(2,2) = ' , MATRIX :                          '
         IMPRES(3,1) = ' EST RESTAUREE                       '
         IMPRES(3,2) = ' IS RESTORED                         '
         WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),TYPESD,
     +                      IMPRES(2,ILANG+1)(1:14),
     +                      NUMBER,IMPRES(3,ILANG+1)
         IF ( TYPESD .EQ. 'MUA ' ) THEN
            JTYPE = 0
         ELSE IF ( TYPESD .EQ. 'AMAT' ) THEN
            JTYPE = 1
         ELSE
           IMPRES(11,1) = ' %% ERREUR TRPROW : TYPE DE S.D. :  '
           IMPRES(11,2) = ' %% ERROR TRPROW : BAD D.S. TYPE :  '
           WRITE (IMPRIM,6002) IMPRES(11,ILANG+1),TYPESD
           CLOSE (NFNOPO)
           NOMNOP(NUMBER) = ' '
           NUMBER = NUMBER - 1
         END IF
         NINOPO(NUMBER) = NIVEAU
C        ---   LIRE LE FICHIER : REMPLIR M(IATA)   ---
         CALL PRMUAM(M,NFNOPO,NIVEAU,JTYPE,NORMIN,NTDL,NTCOEF,IATA,NOMT)
C
         NBRCOU = 1
C
         WRITE ( OUINON , '(A3,I1)' ) 'PRX',NUMBER-1
         CALL READRE(2,OUINON,IAX,NTCOEF,M,NRET)
         WRITE ( OUINON , '(A3,I1)' ) 'PRY',NUMBER-1
         CALL READRE(2,OUINON,IAY,NTCOEF,M,NRET)
         IADX(1) = IAX
         IADY(1) = IAY
         LEXY(1) = NTCOEF
         NP1(1)  = 1
         DO 21 J=1,NTCOEF
            XM( IAX + J - 1 ) =   FLOAT( M( IATA + 2 * ( J - 1 ) + 1 ) )
            XM( IAY + J - 1 ) = - FLOAT( M( IATA + 2 * ( J - 1 )     ) )
   21    CONTINUE
         CALL TUER(NOMT,M)
         XMIO(NUMBER) = 0.
         XMAO(NUMBER) = FLOAT( NTDL )
         YMIO(NUMBER) = - FLOAT( NTDL ) 
         YMAO(NUMBER) = 0.
C
         IMODX = 2
         IMODY = 2
         IF ( NTDL .LE. 30 ) THEN
            XLONG = 6.
            YLONG = 6.
         ELSE IF ( NTDL .LE. 100 ) THEN
            XLONG = 10.
            YLONG = 10.
         ELSE
            XLONG = NTDL / 10.
            YLONG = NTDL / 10.
         END IF
C
         XMIZ(6) = XMIO(NUMBER)
         XMAZ(6) = XMAO(NUMBER)
         YMIZ(6) = YMIO(NUMBER)
         YMAZ(6) = YMAO(NUMBER)
         KFLAG = NUMBER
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
      IMA  = PILE(NUMBER)
      IMA  = IMA + 1
C      IF ( IMA .GT. 5 ) IMA = 1    OPTIM
      IF ( OUINON(1:2) .EQ. '11' ) THEN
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
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D.        ? '
         IMPRES(11,2) = ' NAME OF FILE  CONTAINING THE D.S.? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICNOP)
         GO TO 5003
      ELSE IF ( OUINON(1:2) .EQ. '21' ) THEN
         IMPRES(11,1) = ' EXTREMA EN X A UTILISER          ? '
         IMPRES(11,2) = ' EXTREMA IN X TO CONSIDER         ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( XMIZ(6) )
         CALL LIBRSP( XMAZ(6) )
         IMPRES(11,1) = ' EXTREMA EN Y A UTILISER          ? '
         IMPRES(11,2) = ' EXTREMA IN Y TO CONSIDER         ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( YMIZ(6) )
         CALL LIBRSP( YMAZ(6) )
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
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '40' ) THEN
          IF ( LUXE .EQ. 0 ) THEN
             LUXE = 1
          ELSE
             LUXE = 0
          END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '60' ) THEN
        IF ( IELEG .EQ. 0 ) THEN
            IELEG = 1 
            NOPTRA(3) = 1
         ELSE
            IELEG = 0 
            NOPTRA(3) = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '81' ) THEN
         IMPRES(1,1) = ' EPAISSEUR DES TRAITS ( 1 2 3 ... ) ?'
         IMPRES(1,2) = ' LINE THICKNESS ( 1 2 3 ... ) ?      '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBENT(IEPAIS)
         IEPAIS = MAX( IEPAIS,1 )
         IEPAIS = MIN( IEPAIS,10 )
         NOPTRA(2) = IEPAIS
         GO TO 5000
      ELSE
C        ---   MAUVAIS CHOIX :
         IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
         IMPRES(1,2) = ' NOT AVAILABLE CHOICE : RETYPE THE NUMBER'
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
            CALL LIBRSP(XMIZ(6))
            CALL LIBRSP(YMIZ(6))
            CALL LIBRSP(XMAZ(6))
            CALL LIBRSP(YMAZ(6))
         END IF
         IDEP   = 1
      END IF
      NUMNO = NUMBER
C
      INTERV = 0 
C     OBJET A PRIORI NON DEFORMABLE
      NOPTRA(8) = 1 
      CALL TRAKOU(M,M,M,IADX,IADY,NBRCOU,NP1,LEXY,IPAS,INTERV)
      IMA = PILE(NUMBER)
      XMIZ(6) = XMIZ(IMA)
      XMAZ(6) = XMAZ(IMA)
      YMIZ(6) = YMIZ(IMA)
      YMAZ(6) = YMAZ(IMA)
C     ------   NOUVEAU TRACE    ------
   46 CONTINUE
      IF ( IPAS .NE. 4 ) THEN
         GO TO 3
      END IF
      END
