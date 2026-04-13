       SUBROUTINE TRACOW(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRAKOU ( DESSIN DE COURBES ( F(X,Y) = 0. )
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
      PARAMETER (IMAGE = 10, ICOUR = 10)
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      CHARACTER*80 LIGNE(20)
      CHARACTER*4 OUINON,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1
      CHARACTER*30 LEGX,LEGY,LEGCUR,KINFO*80,CTITRE*80
      LOGICAL ITEST,ISORT,FCUR
      INTEGER PILE ,CSAVE(ICOUR)
      DIMENSION IADX(20,10),IADY(20,10),LEXY(20,10),NP1(20,10)
      DIMENSION IADXX(20),IADYY(20),LEXYXY(20),NP11(20)
      DIMENSION NOPTRA(8,10),NZNOPO(19),NZGEOM(25),NZB(16),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10),NBRCOU(10),
     +          XMIZZ(IMAGE),XMAZZ(IMAGE),YMIZZ(IMAGE),YMAZZ(IMAGE)
      INTEGER POPTRA(8)
      DIMENSION M(*),XM(*)
      DOUBLE PRECISION DM(*)
      COMMON /TRAVA1/ NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IMPLEC,
     +                INILEC,IFIL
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
      COMMON/ CTRQNO /NUMNO,NUMB,NINOPO,NFCOOR,NICOOR,NFB,NIB,POPTRA,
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
 6002 FORMAT(A/1X,78('-'))
 6004 FORMAT(A,2(G15.7)/1X,78('-'))
 6005 FORMAT(A,I6)
 6025 FORMAT(A,I6,A)
 6015 FORMAT(A,A,I6)
 6006 FORMAT(A,A/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
 6008 FORMAT(A,3(G15.7)/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
 6010 FORMAT(' -- TRACE : 0 ,  ETAT ACTUEL : VOIR , FINIR : FIN ',/
     +       ' --         OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- PLOT  : 0 , CURRENT STATUS : VIEW , END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?') 
 7000 FORMAT(1X,I6)
 7010 FORMAT(4(1X,E16.6))
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      INTERV = 0
      NDES   = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      KFLAG  = 0 
      ICHOIX = 0
      FICB   = ' NON ' 
      FICNOP = ' '
      IFLAGF = 0
      INIFON = 0 
      IFONC  = 0
      IREG   = 0
      ITRFON = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO  1 KK = 1, IMAGE
      DO 1 I=1,8
         NOPTRA(I,KK) = 0
    1 CONTINUE
      DO  52 KK = 1, IMAGE
         NOPTRA(2,KK) = 1
   52 CONTINUE
      DO 2 I=1,ICOUR
         NOMNOP(I) = ' '
         PILE(I)   = 0
         LEGX(I)   = ' '
         LEGY(I)   = ' ' 
         ICOUL(I)  = I
         ITRAIT(I) = I-1
         ITYPE(I)  = 0 
         ISYMB(I)  = I  
         ITAIL(I)  = 1 
         IEPAI(I)  = 1
         DO 2 J=1,IMAGE
            LEGCUR(I,J) = ' '
    2 CONTINUE
C     ---   TYPE DU TERMINAL ( PREMIER PASSAGE ) :
      ITERM  = 0
      CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
      IETAI  = 0
      IELEG  = 1
      IEZOOM = 0
      LUXE   = 0
C     ---   INITIALISATIONS POUR LES AXES   ---
      IDEFGR = 0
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
         IMPRES(11,1) = ' | 12 | TITRE DU DESSIN           | '
         IMPRES(11,2) = ' | 12 | PLOT TITLE                | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1) ,KINFO('TITRE')
         IF (INTERV .GT. 0) THEN
           IMPRES(11,1) = ' | 13 | NOMBRE D''INTERVALLE       | '
           IMPRES(11,2) = ' | 13 | NUMBER OF INTERVALS       | '
           WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), INTERV
         ELSEIF (INTERV .LT. 0) THEN
           IMPRES(11,1) = ' | 13 | ECHANTILLONAGE            | '
           IMPRES(11,2) = ' | 13 | SAMPLE SIZE               | '
           WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), ABS(INTERV)
         ELSE
           IMPRES(11,1) = ' | 13 | TRACE CONTINU             | '
           IMPRES(11,2) = ' | 13 | SOLID LINE                | '
           WRITE (IMPRIM,6005) IMPRES(11,ILANG+1),INTERV
           WRITE(IMPRIM,6000)
         ENDIF
         IMPRES(11,1) = ' | 18 | FONCTION ANALYTIQUE       | '
         IMPRES(11,2) = ' | 18 | ANALYTICAL FUNCTION       | '
         IMPRES(1,1) = ' NON                                '
         IMPRES(1,2) = ' NO                                 '
         IMPRES(2,1) = ' OUI                                '
         IMPRES(2,2) = ' YES                                '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IFONC+1,ILANG+1)
         IMPRES(11,1) = ' | 19 | INTERPOLATION             | '
         IMPRES(11,2) = ' | 19 | INTERPOLATION             | '
         IMPRES(1,1) = ' NON                                '
         IMPRES(1,2) = ' NO                                 '
         IMPRES(2,1) = ' OUI                                '
         IMPRES(2,2) = ' YES                                '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITRFON+1,ILANG+1)
         IMPRES(11,1) = ' | 20 | FICHIER A DESSINER        | '
         IMPRES(11,2) = ' | 20 | FILE TO PLOT              | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICNOP(1:LONGN)
         IMPRES(1,1) = ' |    | EXTREMA DES COURBES EN X  | '
         IMPRES(1,2) = ' |    | CURVES''S EXTREMA IN X     | '
         IMPRES(2,1) = ' | 21 | EXTREMA POUR L''AXE DES X  | '
         IMPRES(2,2) = ' | 21 | EXTREMA FOR THE X''AXIS    | '
         IMPRES(3,1) = ' |    | EXTREMA DES COURBES EN Y  | '
         IMPRES(3,2) = ' |    | CURVES''S EXTREMA IN Y     | '
         IMPRES(4,1) = ' | 21 | EXTREMA POUR L''AXE DES Y  | '
         IMPRES(4,2) = ' | 21 | EXTREMA FOR THE Y''AXIS    | '
         WRITE (IMPRIM,6004) IMPRES(1,ILANG+1),XMIO(NUMBER),XMAO(NUMBER)
         WRITE (IMPRIM,6004) IMPRES(2,ILANG+1),XMIZZ(NUMBER),
     +          XMAZZ(NUMBER)
         WRITE (IMPRIM,6004) IMPRES(3,ILANG+1),YMIO(NUMBER),YMAO(NUMBER)
         WRITE (IMPRIM,6004) IMPRES(4,ILANG+1),YMIZZ(NUMBER),
     +          YMAZZ(NUMBER)
         IMPRES(11,1) = ' | 22 | ECHELLE EN X              | '
         IMPRES(11,2) = ' | 22 | X''S SCALE                 | '
         IMPRES(1,1)  = ' LINEAIRE                           '
         IMPRES(1,2)  = ' LINEAR                             '
         IMPRES(2,1)  = ' LOGARITHMIQUE (BASE 10)            '
         IMPRES(2,2)  = ' LOGARITHMIC (BASIS 10)             '
         IMPRES(3,1)  = ' LINEAIRE                           '
         IMPRES(3,2)  = ' LINEAR                             '
         IMPRES(4,1)  = ' LOGARITHMIQUE (BASE 10)            '
         IMPRES(4,2)  = ' LOGARITHMIC (BASIS 10)             '
         ITYPTR = NOPTRA(5,NUMBER) + 1
         IF ( IDEFGR .EQ. 0 ) THEN
            IF ( ITYPTR .EQ. 2 ) THEN
               ITRACX = -1
               NBINTX =  1
            ELSE IF ( ITYPTR .EQ. 3 ) THEN
               ITRACY = -1
               NBINTY =  1
            ELSE IF ( ITYPTR .EQ. 4 ) THEN
               ITRACX = -1
               ITRACY = -1
               NBINTX =  1
               NBINTY =  1
            END IF
         END IF
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITYPTR,ILANG+1)
         IMPRES(11,1) = ' | 22 | ECHELLE EN Y              | '
         IMPRES(11,2) = ' | 22 | Y SCALE                   | '
         IMPRES(2,1)  = ' LINEAIRE                           '
         IMPRES(2,2)  = ' LINEAR                             '
         IMPRES(3,1)  = ' LOGARITHMIQUE (BASE 10)            '
         IMPRES(3,2)  = ' LOGARITHMIC (BASIS 10)             '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITYPTR,ILANG+1)
         IMPRES(11,1) = ' | 30 | TAILLE DU DESSIN          | '
         IMPRES(11,2) = ' | 30 | PLOT SIZE                 | '
         IF ( IETAI .EQ. 0 ) THEN
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),' AUTO'
         ELSE
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),TAILLE
         END IF
         IMPRES(11,1) = ' | 40 | TYPE DES CARACTERES       | '
         IMPRES(11,2) = ' | 40 | CHARACTERS TYPE           | '
         IF ( LUXE .EQ. 0 ) THEN
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),' HARD'
         ELSE
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),' SOFT'
         END IF
         IMPRES(11,1) = ' | 60 | LEGENDE GENERALE          | '
         IMPRES(11,2) = ' | 60 | GENERAL LEGEND            | '
         IMPRES(1,1) = ' NON                                '
         IMPRES(1,2) = ' NO                                 '
         IMPRES(2,1) = ' OUI                                '
         IMPRES(2,2) = ' YES                                '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IELEG+1,ILANG+1)
         IMPRES(11,1) = ' | 61 | LEGENDE SUR LES AXES      | '
         IMPRES(11,2) = ' | 61 | AXES WITH LEGEND          | '
         IF ( LEGX(NUMBER) .EQ. ' '  .AND.  LEGY(NUMBER) .EQ. ' ' ) THEN
            NOPTRA(3,NUMBER) = 0
         END IF
         LEGAXE = NOPTRA(3,NUMBER)
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(LEGAXE+1,ILANG+1)
         IMPRES(11,1) = ' | 62 | DEFINITION DES AXES       | '
         IMPRES(11,2) = ' | 62 | AXES DEFINITION           | '
         IMPRES(3,1) = ' AUTO                               '
         IMPRES(3,2) = ' AUTO                               '
         IMPRES(4,1) = ' MANUELLE                           '
         IMPRES(4,2) = ' PROVIDED BY THE USER               '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IDEFGR+3,ILANG+1)
         IMPRES(11,1) = ' | 63 | COURBE(S) AVEC LEGENDE    | '
         IMPRES(11,2) = ' | 63 | CURVE(S) WITH LEGEND      | '
         IF (LEGCUR(NUMBER,1).EQ.' ' .AND. LEGCUR(NUMBER,1).EQ.' ') THEN
            NOPTRA(4,NUMBER) = 0
         END IF
         LEGCOU = NOPTRA(4,NUMBER)
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(LEGCOU+1,ILANG+1)
         IMPRES(1,1) = ' | 64 | QUADRILLAGE               | '
         IMPRES(1,2) = ' | 64 | GRID                      | '
         IMPRES(10,1) = ' NON'
         IMPRES(10,2) = ' NO '
         IF ( IQUAD .EQ. 1 ) THEN
         IMPRES(10,1) = ' GROSSIER'
         IMPRES(10,2) = ' COARSE'
         END IF
         IF ( IQUAD .EQ. 2 ) THEN
         IMPRES(10,1) = ' FIN'
         IMPRES(10,2) = ' FINE'
         END IF
         WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(10,ILANG+1)
         IMPRES(2,1) = ' AUX TRAITS                         '
         IMPRES(2,2) = ' BY LINES                           '
         IMPRES(3,1) = ' PAR SYMBOLES                       '
         IMPRES(3,2) = ' BY SYMBOLS                         '
         IMPRES(4,1) = ' REMPLISSAGE                        '
         IMPRES(4,2) = ' WITH SHADING                       '
         IMPRES(5,1) = ' HISTOGRAMME                        '
         IMPRES(5,2) = ' HISTOGRAM                          '
         IMPRES(6,1) = ' HISTOGRAMME REMPLISSAGE            '
         IMPRES(6,2) = ' HISTOGRAM  WITH SHADING            '
         IMPRES(1,1) = ' PAR SYMBOLES ET AUX TRAITS         '
         IMPRES(1,2) = ' BY SYMBOLS AND LINES               '
         DO 11 J=1,NBRCOU(NUMBER)
            ITYP = ITYPE(J) + 2
            WRITE ( IMPRES(11,1),'(A27,I2,A7)') 
     +               ' | 80 | TRACE DE LA COURBE ',J,'     | '
            WRITE ( IMPRES(11,2),'(A29,I2,A5)') 
     +               ' | 80 | PLOT OF CURVE ',J,'          | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITYP,ILANG+1)
   11    CONTINUE
         IMPRES(11,1) = ' | 81 | GRAPHISME DES COURBES     | '
         IMPRES(11,2) = ' | 81 | CURVE GRAPHICS            | '
         IMPRES(3,1) = ' AUTO                               '
         IMPRES(3,2) = ' AUTO                               '
         IMPRES(4,1) = ' MANUEL                             '
         IMPRES(4,2) = ' PROVIDED BY THE USER               '
         IF ( ICHOIX .EQ. 0 ) THEN
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(3,ILANG+1)
         ELSE
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(4,ILANG+1)
         END IF      
         IMPRES(11,1) = ' | 82 | EPAISSEUR DES TRAITS      | '
         IMPRES(11,2) = ' | 82 | LINE THICKNESS            | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NOPTRA(2,NUMBER)
         IMPRES(11,1) = ' | 83 | HELP (TRAIT, GRAPHISME)   | '
         IMPRES(11,2) = ' | 83 | HELP (LINE, GRAPHICS)     | '
         WRITE (IMPRIM,6002) IMPRES(11,ILANG+1)
         IMPRES(11,1) = ' | 90 | SAUVEGARDE                | '   
         IMPRES(11,2) = ' | 90 | SAVE CURVES               | '   
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICB
      ELSE 
 1000    CONTINUE 
         IMPRES(1,1) = ' FICHIER  : 0  OU FONCTION : 1 ? '
         IMPRES(1,2) = ' FILE     : 0  OR FUNCTION : 1 ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBENT(IDEP)    
         IF ( IDEP .EQ. 0 ) THEN 
C           ------   ON TRAITE UN FICHIER   ------
            IMPRES(11,1) = ' NOM DU FICHIER A DESSINER        ? '
            IMPRES(11,2) = ' NAME OF THE FILE TO PLOT         ? '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBCAR(FICNOP)
            KFLAG = 0
            GO TO 5003 
         ELSE IF ( IDEP .EQ. 1 ) THEN  
C           ------ ON TRAITE UNE FONCTION   ------  
            NUMBER = NBRESD + 1
C           -----  DEFINITION AUTOMATIQUE DES GRADUATIONS  ------
            IDEFGR    = 0
            NOPTRA(3,NUMBER) = 0
            NOPTRA(4,NUMBER) = 0
            CALL DEFGRA
C
            INIFON         = 1 
            NBRCOU(NUMBER) = 0 
            CALL TRFOAN(M,M,M,IADXX,IADYY,LEXYXY,NP11,IMPRES,IMPRIM,
     +                 ILANG,XMIZZ,XMAZZ,YMIZZ,YMAZZ,
     +                 NBRCOU(NUMBER),IFLAGF,INIFON,LIGNE)
            DO 20 II = 1,NBRCOU(NUMBER) 
               IADX(II,NUMBER) = IADXX(II)
               IADY(II,NUMBER) = IADYY(II)
               LEXY(II,NUMBER) = LEXYXY(II)
               NP1(II,NUMBER)  = NP11(II)
   20       CONTINUE 
            WRITE (NOMNOP(NUMBER),'(A8,I2.2)') 'MANUELLE',NUMBER
            INIFON    = 0
            IMOD      = 1
            KFLAG     = NUMBER 
            GO TO 5000
         ELSE
C           ------  MAUVAIS CHOIX  -------
            IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
            IMPRES(1,2) = ' NOT AVAILABLE CHOICE : TYPE AGAIN   '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            GO TO 1000
         END IF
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
            IMPRES(11,1) = ' %% ERREUR TRACOW : 10 B.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRACOW : 10 DATA AT MOST  '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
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
C        ---   DEFINITION AUTOMATIQUE DES GRADUATIONS   ---
         IDEFGR = 0
         NOPTRA(3,NUMBER) = 0
         NOPTRA(4,NUMBER) = 0
         CALL DEFGRA
C        ---   LIRE LE FICHIER   ---
         READ (NFNOPO,*) NBRCOU(NUMBER)
         LONG = 0
         VALMIX = RINFO('GRAND')
         VALMAX = - VALMIX
         VALMIY = VALMIX
         VALMAY = - VALMIY
         DO 32 J=1,NBRCOU(NUMBER)
            READ (NFNOPO,*) LE
            LONG = LONG + LE
            IF ( J .EQ. 1 ) THEN
               CALL MAXTAM(M,IAMAX,L)
               LETOT = ( L / 2 - 12 )
               WRITE ( OUINON , '(A3,I1)' ) 'VXX',NUMBER-1
               CALL READRE(2,OUINON,IAX,LETOT,M,NRET)
               WRITE ( OUINON , '(A3,I1)' ) 'VYY',NUMBER-1
               CALL READRE(2,OUINON,IAY,LETOT,M,NRET)
               IADX(J,NUMBER) = IAX
               IADY(J,NUMBER) = IAY
            ELSE
               IADX(J,NUMBER) = IADX(J-1,NUMBER) + LEXY(J-1,NUMBER)
               IADY(J,NUMBER) = IADY(J-1,NUMBER) + LEXY(J-1,NUMBER)
            END IF
            LEXY(J,NUMBER) = LE
            NP1(J,NUMBER) = 1
            READ (NFNOPO,*) ( XM(IADX(J,NUMBER)+I-1),I=1,LE)
            READ (NFNOPO,*) ( XM(IADY(J,NUMBER)+I-1),I=1,LE)
            CALL MINMAX(LE,XM(IADX(J,NUMBER)),1,1,1,1,VALMIX,VALMAX)
            CALL MINMAX(LE,XM(IADY(J,NUMBER)),1,1,1,1,VALMIY,VALMAY)
            IF ( J .EQ. 1 ) THEN
               XMIO(NUMBER) = VALMIX
               XMAO(NUMBER) = VALMAX
               YMIO(NUMBER) = VALMIY
               YMAO(NUMBER) = VALMAY
            ELSE
               XMIO(NUMBER) = MIN( VALMIX,XMIO(NUMBER) )
               XMAO(NUMBER) = MAX( VALMAX,XMAO(NUMBER) )
               YMIO(NUMBER) = MIN( VALMIY,YMIO(NUMBER) )
               YMAO(NUMBER) = MAX( VALMAY,YMAO(NUMBER) )
            END IF
   32    CONTINUE
         XMIZZ(NUMBER) = XMIO(NUMBER)
         XMAZZ(NUMBER) = XMAO(NUMBER)
         YMIZZ(NUMBER) = YMIO(NUMBER)
         YMAZZ(NUMBER) = YMAO(NUMBER)
         WRITE ( OUINON , '(A3,I1)' ) 'VXX',NUMBER-1
         CALL READRE(2,OUINON,IAX,LONG,M,NRET)
         WRITE ( OUINON , '(A3,I1)' ) 'VYY',NUMBER-1
         CALL READRE(2,OUINON,IAY,LONG,M,NRET)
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
      IF ( OUINON(1:2) .EQ. '11' ) THEN
C    CHANGEMENT DE DEVICE
        CALL ENDDEV(-ABS(ITERM))
        ITERM = 0
        CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '12' ) THEN
C    CHANGEMENT DE TITRE
        IMPRES(11,1) = 'TITRE DU DESSIN ?'
        IMPRES(11,2) = 'JOB TITLE ?      '
        WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(CTITRE)
        CALL TITRE(CTITRE)
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '13' ) THEN
C    TRACE CONTINUE OU INTERVALLE DE TRACER
        IMPRES(11,1) = ' -- NOMBRE D''INTERVALLES DE TRACER '
        IMPRES(10,1) =  '  0 TRACE CONTINUE, <0 ECHANTILLONAGE? '
        IMPRES(11,2) = ' -- NUMBER OF INTERVALS TO PLOT     '
        IMPRES(10,2) =  '  0 SOLID LINE, <0 SAMPLE ? '
        WRITE(IMPRIM,6001) IMPRES(11,ILANG+1),IMPRES(10,ILANG+1)
        CALL LIBENT(INTERV)
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '18' ) THEN
C     TRAITER UNE FONCTION ANALYTIQUE 
        NBOLD = NBRCOU(NUMBER)
        CALL TRFOAN(M,M,M,IADXX,IADYY,LEXYXY,NP11,IMPRES,IMPRIM,
     +              ILANG,XMIZZ,XMAZZ,YMIZZ,YMAZZ,
     +              NBRCOU(NUMBER),IFLAGF,INIFON,LIGNE)
        DO 21 II = NBOLD+1,NBRCOU(NUMBER) 
            IADX(II,NUMBER) = IADXX(II)
            IADY(II,NUMBER) = IADYY(II)
            LEXY(II,NUMBER) = LEXYXY(II)
            NP1(II,NUMBER)  = NP11(II)
   21   CONTINUE 
        IMOD = 1
        KFLAG   = NUMBER 
        IFONC   = 1
        GO TO 5000 
      ELSE IF ( OUINON(1:2) .EQ. '19' ) THEN 
         IREG   = MOD( IREG,2 ) - 1
         IREG   = ABS( IREG )
         ITRFON = 0 
         DO 22 II = 1,NBRCOU(NUMBER) 
            IADXX(II)  = IADX(II,NUMBER)
            IADYY(II)  = IADY(II,NUMBER)
            LEXYXY(II) = LEXY(II,NUMBER)
            NP11(II)   = NP1(II,NUMBER)
   22    CONTINUE 
         NBOLD = NBRCOU(NUMBER)
         CALL CALREG(M,M,M,IADXX,IADYY,LEXYXY,NP11,IMPRES,IMPRIM,ILANG,
     +               NBRCOU(NUMBER),IFLAGF,ITRFON)
         IF ( ITRFON.EQ.0 ) THEN 
           DO 23 II = NBOLD+1,NBRCOU(NUMBER) 
             IADX(II,NUMBER) = IADXX(II)
             IADY(II,NUMBER) = IADYY(II)
             LEXY(II,NUMBER) = LEXYXY(II)
             NP1(II,NUMBER)  = NP11(II)
   23      CONTINUE 
         END IF
         GO TO 5000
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
         IMPRES(11,1) = ' NOM DU FICHIER A DESSINER        ? '
         IMPRES(11,2) = ' NAME OF THE FILE TO PLOT         ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICNOP)
         IMOD = 1
         IDEP = 1 
         DO 35 I=1,ICOUR
            ICOUL(I)  = I
            ITRAIT(I) = I
            ITYPE(I)  = 0 
            ISYMB(I)  = I  
            ITAIL(I)  = 1 
            IEPAI(I)  = 1  
   35    CONTINUE
         GO TO 5003
      ELSE IF ( OUINON(1:2) .EQ. '21' ) THEN
         IMPRES(11,1) = ' EXTREMA EN X A UTILISER          ? '
         IMPRES(11,2) = ' X''S EXTREMA TO CONSIDER         ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( XMIZZ(NUMBER) )
         CALL LIBRSP( XMAZZ(NUMBER) )
         IMPRES(11,1) = ' EXTREMA EN Y A UTILISER          ? '
         IMPRES(11,2) = ' Y''S EXTREMA TO CONSIDER         ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( YMIZZ(NUMBER) )
         CALL LIBRSP( YMAZZ(NUMBER) )
         IMOD = 1
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '22' ) THEN
         IMPRES(11,1) = ' X Y LIN     : 0 , X LOG Y LIN : 1   '
         IMPRES(11,2) = ' X LIN Y LOG : 2 , X Y LOG     : 3 ? '
         WRITE (IMPRIM,6001) IMPRES(11,1)
         WRITE (IMPRIM,6001) IMPRES(11,2)
         CALL LIBENT( NOPTRA(5,NUMBER) )
         IMOD = 1
         IDEFGR = 0
         CALL DEFGRA
         XMIZZ(NUMBER) = XMIO(NUMBER)
         XMAZZ(NUMBER) = XMAO(NUMBER)
         YMIZZ(NUMBER) = YMIO(NUMBER)
         YMAZZ(NUMBER) = YMAO(NUMBER)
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
C            !!!  PERIFERIQUE DE TYPE IMPRIMANTE ( ITERM = 7 )
             LUXE = 0
          END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '60' ) THEN
        IF ( IELEG .EQ. 0 ) THEN
            IELEG = 1
         ELSE
            IELEG = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '61' ) THEN
        IF ( NOPTRA(3,NUMBER) .EQ. 0 ) THEN
            NOPTRA(3,NUMBER) = 1
            IMPRES(1,1) = ' LEGENDE POUR L''AXE DES X         ? '
            IMPRES(1,2) = ' LEGEND FOR X AXIS                 ? '
            IMPRES(2,1) = ' LEGENDE POUR L''AXE DES Y         ? '
            IMPRES(2,2) = ' LEGEND FOR Y AXIS                 ? '
            IMPRES(3,1) = ' ENTRE QUOTES  S.V.P.              ! '
            IMPRES(3,2) = ' BETWEEN QUOTES PLEASE             ! '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            WRITE (IMPRIM,6001) IMPRES(3,ILANG+1)
            CALL LIBCAR(LEGX(NUMBER))
            WRITE (IMPRIM,6001) IMPRES(2,ILANG+1)
            WRITE (IMPRIM,6001) IMPRES(3,ILANG+1)
            CALL LIBCAR(LEGY(NUMBER))
         ELSE
            NOPTRA(3,NUMBER) = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '62' ) THEN
         CALL DEFGRX(NOPTRA(5,NUMBER),NOPTRA(3,NUMBER),LEGX(NUMBER),
     +               LEGY(NUMBER))
         NOP3 = NOPTRA(3,NUMBER)
         CALL DEFGRY(NOPTRA(5,NUMBER),NOPTRA(3,NUMBER),LEGX(NUMBER),
     +               LEGY(NUMBER))
         NOPTRA(3,NUMBER) = MAX( NOPTRA(3,NUMBER),NOP3 )
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '63' ) THEN
        IF ( NOPTRA(4,NUMBER) .EQ. 0 ) THEN
            NOPTRA(4,NUMBER) = 1
            DO 34 J=1,NBRCOU(NUMBER)
               IMPRES(1,1) = ' LEGENDE POUR LA COURBE              '
               IMPRES(1,2) = ' LEGEND FOR CURVE                    '
               WRITE (IMPRIM,6005) IMPRES(1,ILANG+1),J
               CALL LIBMAJ(LEGCUR(NUMBER,J))
   34       CONTINUE
         ELSE
            NOPTRA(4,NUMBER) = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '64' ) THEN  
         IMPRES(1,1)  = '  PAS DE QUADRILLAGE     : 0'
         IMPRES(2,1)  = '  QUADRILLAGE GROSSIER   : 1'
         IMPRES(3,1)  = '  QUADRILLAGE FIN        : 2'
         IMPRES(1,2)  = '  NO GRID                : 0'
         IMPRES(2,2)  = '  COARSE GRID            : 1'
         IMPRES(3,2)  = '  FINE   GRID            : 2'
         WRITE(IMPRIM,6001) IMPRES(1,ILANG+1),
     +     IMPRES(2,ILANG+1),IMPRES(3,ILANG+1)
         CALL LIBENT (IQUAD)
         IQUAD = MAX(0,IQUAD)
         IQUAD = MIN(2,IQUAD)
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '80' ) THEN
C        ---   DEFINIR LE TYPE DE TRAITS   ---
         IMPRES(11,1) = '  COURBES TRACEES               '
         IMPRES(11,2) = '  CURVES PLOTTED                '
         IMPRES(1,1)  = '  AUX TRAITS ET SYMBOLES : -1'
         IMPRES(2,1)  = '  AUX TRAITS             :  0'
         IMPRES(3,1)  = '  AUX SYMBOLES           :  1'
         IMPRES(4,1)  = '  REMPLISSAGE            :  2'
         IMPRES(5,1)  = '  HISTOGRAMME            :  3'
         IMPRES(6,1)  = '  HISTO. REMPLISSAGE     :  4'
         IMPRES(1,2)  = '  USING LINES AND SYMBOLS: -1'
         IMPRES(2,2)  = '  USING LINES            :  0'
         IMPRES(3,2)  = '  USING SYMBOLS          :  1'
         IMPRES(4,2)  = '  SHADING                :  2'
         IMPRES(5,2)  = '  HISTOGRAM              :  3'
         IMPRES(6,2)  = '  HISTO. WITH SHADING    :  4'
         WRITE(IMPRIM,6001) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1),
     +     IMPRES(2,ILANG+1),IMPRES(3,ILANG+1),IMPRES(4,ILANG+1),
     +     IMPRES(5,ILANG+1),IMPRES(6,ILANG+1) 
         IMPRES(7,1)  = '  TYPE POUR TRACER LA COURBE NUMERO '
         IMPRES(7,2)  = '  PLOTTING TYPE FOR CURVE NUMBER '
         DO 10 J=1,MIN(NBRCOU(NUMBER),ICOUR)
         WRITE (IMPRIM,6005) IMPRES(7,ILANG+1),J 
C           ------   TYPE DU TRACE   ------
            CALL LIBENT(IOPT)
            IF (IOPT .GT. 4 .OR. IOPT .LT. -1)  IOPT = 0
            IF (IOPT .EQ. 2 .AND. NBRCOU(NUMBER) .GT. 1) IOPT = 0 
            IF (IOPT .EQ. 4 .AND. NBRCOU(NUMBER) .GT. 1) IOPT = 3  
            ITYPE(J) = IOPT 
   10   CONTINUE
        GO TO 5000  
      ELSE IF ( OUINON(1:2) .EQ. '81' ) THEN 
         IF ( ICHOIX .EQ. 0 ) THEN
            ICHOIX = 1 
         ELSE
            ICHOIX = 0 
            DO 13 J=1,MIN(NBRCOU(NUMBER),ICOUR)
               ICOUL(J)  = J
               ITRAIT(J) = J
               ISYMB(J)  = J  
               ITAIL(J)  = 1 
               IEPAI(J)  = 1  
  13        CONTINUE 
            GO TO 5000
         END IF
         IMPRES(8,1)  = '  EPAISSEUR COULEUR GRAPHISME '
         IMPRES(8,2)  = '  THICKNESS COLOR GRAPHICS    '
         IMPRES(9,1)  = '  SYMBOLE EPAISSEUR COULEUR TAILLE '
         IMPRES(9,2)  = '  SYMBOL THICKNESS COLOUR SIZE '
         IMPRES(10,1) = '  COULEUR '
         IMPRES(10,2) = '  COLOUR '                            
         IMPRES(11,1)  = '  SYMBOLE EPAIS COUL TAIL GRAPHISME'
         IMPRES(11,2)  = '  SYMBOL THICKNESS COL SIZE GRAPHICS'
         DO 12 J=1,MIN(NBRCOU(NUMBER),ICOUR)
C           ------   TYPE DU TRACE   ------
            IOPT = ITYPE(J) 
C
            IF ( IOPT .EQ. 4 ) THEN 
               WRITE (IMPRIM,6005) IMPRES(10,ILANG+1),J 
               CALL LIBENT(JOPT) 
               ICOUL(J) = JOPT
               ITRAIT(J) = 0
               ISYMB(J)  = 0  
               ITAIL(J)  = 0 
               IEPAI(J)  = 1
               GO TO 12
            END IF 
            IF ( IOPT .EQ. 3 ) THEN 
               WRITE (IMPRIM,6005) IMPRES(8,ILANG+1),J 
               CALL LIBENT(JOPT) 
               JOPT = MAX(1,JOPT)
               JOPT = MIN(10,JOPT)
               IEPAI(J) = JOPT
               CALL LIBENT(JOPT)
               ICOUL(J) = JOPT
               CALL LIBENT(JOPT)
               ITRAIT(J) = JOPT 
               ISYMB(J)  = 0  
               ITAIL(J)  = 0 
               GO TO 12
            END IF 
            IF ( IOPT .EQ. 2 ) THEN 
               WRITE (IMPRIM,6005) IMPRES(10,ILANG+1),J 
               CALL LIBENT(JOPT) 
               ICOUL(J) = JOPT
               ITRAIT(J) = 0
               ISYMB(J)  = 0  
               ITAIL(J)  = 0 
               IEPAI(J)  = 1
               GO TO 12
            END IF
            IF ( IOPT .EQ. 1 ) THEN 
               WRITE (IMPRIM,6005) IMPRES(9,ILANG+1),J 
               CALL LIBENT(JOPT) 
               ISYMB(J) = JOPT
               CALL LIBENT(JOPT) 
               JOPT = MAX(1,JOPT)
               JOPT = MIN(10,JOPT)
               IEPAI(J) = JOPT
               CALL LIBENT(JOPT) 
               ICOUL(J) = JOPT
               CALL LIBENT(JOPT) 
               JOPT = MAX(0,JOPT)
               JOPT = MIN(3,JOPT)
               ITAIL(J) = JOPT
               ITRAIT(J) = 0
               GO TO 12
            END IF
            IF ( IOPT .EQ. 0 ) THEN 
               WRITE (IMPRIM,6005) IMPRES(8,ILANG+1),J 
               CALL LIBENT(JOPT) 
               JOPT = MAX(1,JOPT)
               JOPT = MIN(10,JOPT)
               IEPAI(J) = JOPT
               CALL LIBENT(JOPT) 
               ICOUL(J) = JOPT
               CALL LIBENT(JOPT) 
               ITRAIT(J) = JOPT
               GO TO 12
            END IF
            IF ( IOPT .EQ. - 1 ) THEN 
               WRITE (IMPRIM,6005) IMPRES(11,ILANG+1),J 
               CALL LIBENT(JOPT) 
               ISYMB(J) = JOPT
               CALL LIBENT(JOPT) 
               JOPT = MAX(1,JOPT)
               JOPT = MIN(10,JOPT)
               IEPAI(J) = JOPT
               CALL LIBENT(JOPT) 
               ICOUL(J) = JOPT
               CALL LIBENT(JOPT) 
               JOPT = MAX(0,JOPT)
               JOPT = MIN(3,JOPT)
               ITAIL(J) = JOPT
               CALL LIBENT(JOPT)
               ITRAIT(J) = JOPT 
               GO TO 12
            END IF
   12   CONTINUE
        GO TO 5000  
      ELSE IF ( OUINON(1:2) .EQ. '82' ) THEN
         IMPRES(1,1) = ' EPAISSEUR DES TRAITS ( 1 2 3 ... ) ?'
         IMPRES(1,2) = ' LINE THICKNESS ( 1 2 3 ... ) ?  '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBENT(IEPAIS)
         IEPAIS = MAX( IEPAIS,1 )
         IEPAIS = MIN( IEPAIS,10 )
         NOPTRA(2,NUMBER) = IEPAIS
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '83' ) THEN 
         CALL DEFGRI
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '90' ) THEN                         
47       CONTINUE
         IMPRES(1,1) = ' -- NOM DU FICHIER DE SAUVEGARDE'
         IMPRES(1,2) = ' -- NAME OF THE SAVING FILE     '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)                        
         CALL LIBCAR(FICB)
         CALL TRUNIT(NFBD)
         CALL OUVRIR(NFBD,FICB,' ',0,IOSTAT)
         IF(IOSTAT.NE.0) GOTO 47
         IMPRES(1,1) = ' -- SAUVER LA COURBE NUMERO '
         IMPRES(1,2) = ' -- SAVING CURVE NUMBER '
         IMPRES(2,1) = ' OUI-NON ? '
         IMPRES(2,2) = ' YES-NO ?'   
         NBRSAV = 0
         DO 48 I=1,NBRCOU(NUMBER) 
            CSAVE(I) = 0 
  481       CONTINUE
            WRITE (IMPRIM,6025) IMPRES(1,ILANG+1),I,IMPRES(2,ILANG+1) 
            CALL LIBMAJ(OUINON)
            IF (  OUINON .EQ. 'O   ' .OR. OUINON .EQ. 'OUI '
     +       .OR. OUINON .EQ. '1   ' .OR. OUINON .EQ. 'YES ' 
     +       .OR. OUINON .EQ. 'Y   ' .OR. OUINON .EQ. 'SI  ') THEN 
               CSAVE(I) = 1 
               NBRSAV = NBRSAV + 1 
            ELSE IF (OUINON .EQ. 'N   ' .OR. OUINON .EQ. '0   ' .OR.
     +               OUINON .EQ. 'NO  ' .OR. OUINON .EQ. 'NON ') THEN 
               CSAVE(I) = 0
            ELSE 
               GO TO 481
            END IF
48       CONTINUE
         WRITE (NFBD,7000) NBRSAV
         DO 49 I=1,NBRCOU(NUMBER)
            IF ( CSAVE(I)  .EQ. 1 ) THEN
               WRITE (NFBD,7000) LEXY(I,NUMBER)
               WRITE (NFBD,7010) ( XM( IADX(I,NUMBER)+J-1 ),
     +                                     J=1,LEXY(I,NUMBER) )
               WRITE (NFBD,7010) ( XM( IADY(I,NUMBER)+J-1 ),
     +                                     J=1,LEXY(I,NUMBER) ) 
            END IF
49       CONTINUE
         CLOSE(NFBD)
         GOTO 5000
      ELSE
C        ---   MAUVAIS CHOIX :
         IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
         IMPRES(1,2) = ' CHOICE NOT AVAILABLE: RETYPE THE NUMBER'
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
            CALL LIBRSP(XMIZZ(NUMBER))
            CALL LIBRSP(YMIZZ(NUMBER))
            CALL LIBRSP(XMAZZ(NUMBER))
            CALL LIBRSP(YMAZZ(NUMBER))
         END IF
         IDEP   = 1
      END IF
      NUMNO = NUMBER
C
      DO 51 JJ = 1 , 8
        POPTRA(JJ)=NOPTRA(JJ,NUMBER)
   51 CONTINUE 
C     IMAGE DEFORMABLE  ==> POPTRA(8) = 0
      POPTRA(8) = 0
      XMIZ(6) = XMIZZ(NUMBER)
      XMAZ(6) = XMAZZ(NUMBER)
      YMIZ(6) = YMIZZ(NUMBER)
      YMAZ(6) = YMAZZ(NUMBER)
      CALL TRAKOU(M,M,M,IADX(1,NUMBER),IADY(1,NUMBER),NBRCOU(NUMBER),
     +            NP1(1,NUMBER),LEXY(1,NUMBER),IPAS,INTERV)
      IMA = PILE(NUMBER)
C     ------   NOUVEAU TRACE    ------
   46 CONTINUE
      IF ( IPAS .NE. 4 ) THEN
         GO TO 3
      END IF
      END
