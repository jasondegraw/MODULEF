      SUBROUTINE TRMACW(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRMACO ( DESSIN DE MAILLAGE 2D )
C  ---      DEFORME , ISOVALEURS , VITESSES ...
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
      INTEGER MAXISO
      PARAMETER (MAXISO=200)
      PARAMETER (NCOUP = 7,NBREF=200)
      CHARACTER*72 FICMAC(2),NOMMAI(10),FICB,NOMB(10),NOMCOO(10),NOMSD
     +             ,NOMCOU,NMECOU(NCOUP)*3,TAB(NCOUP)*4,KINFO*80,
     +             CTITRE*256
      CHARACTER*4 OUINON,TYPESD,IMPRES(11,2)*44,NUMALP*1
     +            ,MNEMON
      CHARACTER*30 LEGX,LEGY,LEGCUR
      LOGICAL ITEST,FCUR,EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,
     + SOFTCO,REMPLI,TRACFL,LVIDE
      INTEGER PILE,SPECTR,COLIMP(0:10)
      DIMENSION NOPTRA(8),NOPXXX(8),NZCOOR(19),NZMAIL(67),NZB(16),
     +          NFB(10),NIMAIL(10),NIB(10),
     +          NFCOOR(10),NICOOR(10),VALIMP(10)
      DIMENSION M(*),XM(*),VALEUR(MAXISO),INDIC(NBREF)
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
C     ******  TYPE ET VALEUR DES COUPES
      COMMON/ COUPES /IDFCOU,NBCOUP,NTYCOU(NCOUP),COUMIN(NCOUP),
     +          COUMAX(NCOUP),NDLCOU(NCOUP),COUPMI(NCOUP),COUPMA(NCOUP)
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)
C     ******  COMMONS PROPRES A TRAKOU   ******
      COMMON/ LEGEN2 /LEGX(10),LEGY(10),LEGCUR(20,10)
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
      DATA NMECOU /'VC ','DX ','DY ','GR ','ADX','ADY','AGR'/
 1000 FORMAT(' %% ERREUR TRMACW : 10 S.D. MAXI    ')                    #F
C1000 FORMAT(' %% ERROR TRMACW : 10 D.S. AT MOST  ')                    #GB
 2000 FORMAT('  %% ERREUR TRMACW : MAUVAIS NOM DE FICHIER OU ',
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)
 2001 FORMAT('  %% ERROR TRMACW : WRONG FILE NAME         OR ',
     +       'FILE ',I2,' ALREADY CONNECTED : ',A)
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1080 FORMAT(1X,A,' : '/A/A/A)
 1100 FORMAT('  -- CAS DE CHARGE A DESSINER ( ENTRE 1 ET ',I3,' ) ? ')
 1101 FORMAT('  -- LOAD CASE TO PLOT        ( FROM 1 TO ',I3,' )  ? ')
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
 2010 FORMAT(1X,A/A/A/A/A/A)
 3140 FORMAT(A37,A)
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6004 FORMAT(A35,A)
 6003 FORMAT(A21,A)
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
 6013 FORMAT(A18,I4,A14,I4,A14,A4)
 6014 FORMAT('  ** ERREUR TRMACW: LE CAS 3D EST TRAITE PAR TRC3XX')
 6015 FORMAT('  ** ERROR TRMACW: THE 3D CASE IS TREATED BY TRC3XX')
 6016 FORMAT(A,8(A4,1X))
 6017 FORMAT('  ** ERREUR TRMACW: RECOMMENCER')
 6018 FORMAT('  ** ERROR TRMACW: BEGIN AGAIN')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NDES   = 0
      NBRESD = 0
      NUMB   = 1
      NUMBER = 0
      KFLAGM = 0
      KFLAGC = 0
      NFICC  = 1000
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,8
         NOPTRA(I) = 0
    1 CONTINUE
      NOPTRA(1) = 1
      NOPTRA(7) = 1
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      LUXE   = 0
      DO 2 I=1,10
         NOMMAI(I) = ' '
         NOMCOO(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
         LEGX(I)   = ' '
         LEGY(I)   = ' '
    2 CONTINUE
C     ---   INITIALISATIONS POUR UN TRACE DE CHAMP DE DEFORME :
         RAPORT = 100.
         SHRINK = .8
         NDSMT  = 1
         NTAB4  = 1
C     ---   INITIALISATIONS POUR UN TRACE DE CHAMP DE VITESSES :
         FLECHE = 2.
         IFLEC  = - 1
         TRACFL = .TRUE.
C     ---   INITIALISATIONS POUR UN TRACE D'ISOVALEURS :
         IELEM  = 1
         LINDIC = 1
         IEQUI  = 1
         SPECTR = 1
         NEQUI  = 20
         NDT    = 101
C     ---   INITIALISATIONS POUR UN TRACE DE COUPE
         IDFCOU = 0
         NBCOUP = 1
         DO 110 J = 1 , NCOUP
  110      NDLCOU(J) = 101
         NTYCOU(1) = 1
         NOMCOU  = 'VC '
C     ---   TYPE DU TERMINAL ( PREMIER PASSAGE ) :
      ITERM = 0
      CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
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
         IMPRES(5,1) = 'MAILLAGE ET COUPES D''UNE S.D. B    '
         IMPRES(5,2) = 'MESH AND CUT OF A D.S. B            '
         IMPRES(6,1) = 'MAILLAGE ET FLUX D''UNE S.D. B      '
         IMPRES(6,2) = 'MESH AND FLUX OF A D.S. B           '
         ITRAC = NOPTRA(2) + 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITRAC,ILANG+1)
         IMPRES(11,1) = ' | 11 | NUMERO DU PERIPHERIQUE    | '
         IMPRES(11,2) = ' | 11 | DEVICE NUMBER             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1) ,ITERM
         IMPRES(11,1) = ' | 12 | TITRE DU DESSIN           | '
         IMPRES(11,2) = ' | 12 | PLOT TITLE                | '
         CTITRE = KINFO('TITRE')
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),CTITRE(1:72)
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
            IMPRES(11,2) = ' | 27 | ARRAY B4 SELECTED         | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NTAB4
         END IF
         IF ( NOPTRA(2) .EQ. 1 ) THEN
            IMPRES(11,1) = ' | 22 | RAPPORT DE DEFORMATION    | '
            IMPRES(11,2) = ' | 22 | DEFORMATION RATIO         | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),RAPORT
         ELSE IF ( NOPTRA(2) .EQ. 2 ) THEN
C            TEXTE RELATIF AUX ISO
             CALL IMPISO(NDT,SPECTR,NOPTRA,IEQUI,NEQUI,1)
         ELSE IF ( NOPTRA(2) .EQ. 3 .OR. NOPTRA(2) .EQ. 5) THEN
            IMPRES(11,1) = ' | 29 | FLECHE MAXI EN CM.        | '
            IMPRES(11,2) = ' | 29 | BIGEST ARROW IN CM.       | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),FLECHE
            IMPRES(11,1) = ' | 28 | EXTREMITE DES FLECHES     | '
            IMPRES(11,2) = ' | 28 | ARROW ENDS                | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),IFLEC
            IF (NOPTRA(2) .EQ. 5) THEN
              IMPRES(11,1) = ' | 32 | INCONNUE CHOISIE          | '
              IMPRES(10,1) = ' | 32 | MNEMONIQUE CHOISI         | '
              IMPRES(11,2) = ' | 32 | UNKNOWN CHOSEN            | '
              IMPRES(10,2) = ' | 32 | MNEMONIQUE CHOSEN         | '
              NDT1 = NDT /100
              NDT2 = NDT - 100*NDT1
              INTER = MNEMO(NDT2,MNEMON,0)
              WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NDT1
              WRITE (IMPRIM,6006) IMPRES(10,ILANG+1),MNEMON
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                          IMPRES(I+1,ILANG+1)
            IMPRES(11,1) = ' | 56 | VISUALISATION DU FLUX     | '
            IMPRES(11,2) = ' | 56 | VISUALISATION OF FLUX     | '
            IMPRES(1,1)  = ' SUR LES  REFERENCEES             '
            IMPRES(1,1)  = ' ON THE REFERENCES                '
            IMPRES(2,1)  = ' PARTOUT                          '
            IMPRES(2,2)  = ' EVERYWHERE                       '
            IMPRES(3,1)  = ' SUR  CERTAINES FRONTIERES        '
            IMPRES(3,2)  = ' ON  SOME  BOUNDARIES             '
            INDIC1 = INDIC(1)
            IF (INDIC1 .LT. 0 ) INDIC1 = 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(INDIC1+2,ILANG+1)
            ENDIF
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
         ELSE IF ( NOPTRA(2) .EQ. 4 ) THEN
            CALL INQCUR(FCUR)
            IF ( FCUR) THEN
              IMPRES(11,1) = ' | 37 | SELECTION DE LA COUPE     | '
              IMPRES(11,2) = ' | 37 | CUT SELECTION             | '
              IF (IDFCOU .EQ. 0) THEN
                WRITE (IMPRIM,6006) IMPRES(11,ILANG+1) ,'AUTO'
              ELSE
                WRITE (IMPRIM,6006) IMPRES(11,ILANG+1) ,'MANU'
              ENDIF
            ENDIF
            IMPRES(11,1) = ' | 38 | INCONNUE CHOISIE          | '
            IMPRES(11,2) = ' | 38 | UNKNOWN CHOSEN            | '
            WRITE (IMPRIM,6012) IMPRES(11,ILANG+1),(NDLCOU(I)/100 ,
     +                I=1,NBCOUP)
            WRITE(IMPRIM,6000)
            DO 114 I = 1 , NBCOUP
              NDT2 = NDLCOU(I) - (NDLCOU(I)/100)*100
              INTER = MNEMO(NDT2,TAB(I),0)
  114       CONTINUE
            IMPRES(11,1) = ' | 38 | MNEMO CHOISIE             | '
            IMPRES(11,2) = ' | 38 | MNEMO CHOSEN              | '
            WRITE (IMPRIM,6016) IMPRES(11,ILANG+1),(TAB(I) ,
     +                I=1,NBCOUP)
            WRITE(IMPRIM,6000)
            IMPRES(11,1) = ' | 39 | TYPE DES FONCTION(S)      | '
            IMPRES(11,2) = ' | 39 | TYPE OF FUNCTION(S)       | '
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),NOMCOU
         END IF
C
C        LEGENDE GENERAL
C
         CALL IMPGEN(IETAI,TAILLE,LUXE,NOPTRA,SHRINK,IELEG,0)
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
            IMPRES(11,1) = ' %% ERREUR TRMACW : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRMACW : 10 D.S. AT MOST  '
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
            IMPRES(11,1) = ' %% ERREUR TRMACW : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRMACW : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1),'COOR'
            WRITE(IMPRIM,1000)
            CALL ARRET(1000) 
         END IF
         NOMCOO(NUMBER) = FICMAC(2)
      END IF
      IF (IOSTA1.NE.0 .OR. IOSTA2.NE. 0 ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE(IMPRIM,2001) NFMAIL,FICMAC(1)
            WRITE(IMPRIM,2001) NFCOO,FICMAC(2)
         ELSE
            WRITE(IMPRIM,2000) NFMAIL,FICMAC(1)
            WRITE(IMPRIM,2000) NFCOO,FICMAC(2)
         END IF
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
      DO 4 K=1,20
C     IFIL DE 1 A 20 REPRESENTE LE COMMON TRAVA1
         IFIL(K) = M( IAN0 + K - 1 )
    4 CONTINUE
      NDIM = M( IAN2 )
      NINCFV = M( IAN2 + 1)
      IF ( NDIM .EQ. 3 ) THEN
          IF (ILANG .EQ. 0) THEN
            WRITE(IMPRIM,6014)
          ELSE
            WRITE(IMPRIM,6015)
          ENDIF
          CALL ARRET(6014)
      END IF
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
      ELSE IF  ( OUINON(1:1) .EQ. 'S' .OR. OUINON(1:1) .EQ. 'V' ) THEN
         GOTO 5000
      ELSE IF  ( OUINON(1:1) .EQ. 'E' .OR. OUINON(1:1) .EQ. 'F'
     +      .OR. OUINON(1:1) .EQ. 'E' .OR. OUINON(1:1) .EQ. 'F' ) THEN
         IPAS= 4
         CALL ENDDEV(ABS(ITERM))
         GOTO 46
      END IF
C      IMA  = PILE(NUMBER)     OPTIM
C      IMA  = IMA + 1
      IF ( OUINON(1:2) .EQ. '10' ) THEN
         IMPRES(2,1) = ' MAILLAGE   : 0  --  DEFORMEE : 1   '
         IMPRES(2,2) = ' MESH       : 0  --  DEFORMATION: 1 '
         IMPRES(3,1) = ' ISOVALEURS : 2  --  VITESSE  : 3   '
         IMPRES(3,2) = ' ISOVALUES  : 2  --  VELOCITY : 3   '
         IMPRES(4,1) = ' COUPE      : 4  --  FLUX     : 5 ? '
         IMPRES(4,2) = ' CUT        : 4  --  FLUX     : 5 ? '
         IMPRES(1,1) = ' TYPE DE DESSIN '
         IMPRES(1,2) = ' PLOT TYPE      '
  104    WRITE (IMPRIM,1080) (IMPRES(I,ILANG+1),I=1,4)
         CALL LIBENT(NOPTRA(2))
         ITRAC = NOPTRA(2)
         IF (ITRAC .GT.5 .OR. ITRAC .LT. 0) GOTO 104
         IF (ITRAC .EQ. 2) THEN
C          ISOVALEURS
           NOPTRA(7) = 0
         ELSE IF (ITRAC .EQ. 1) THEN
C           DEFORMEE
           NOPTRA(7) = 1
            IMOD = 1
         ELSE IF (ITRAC .EQ. 4)  THEN
           CALL DEFGRA
           NBINTX    = 5
           NBINTY    = 5
           TAIXX = .7
           TAIXY = .7
           TAIYY = .7
           TAIYX = .7
         ELSE IF (ITRAC .EQ. 5) THEN
C
C        CHANGEMENT DU MNEMONIQUE DE L'INCONNUE VARIATIONNEL
C
            MNEMON = 'TRAN'
            INTER = MNEMO(NDT2,MNEMON,1)
            NDT = (NDT/100)*100 + NDT2
C
C          STOCKAGE DES REFERENCES
            INDIC(1) =0
          ELSE IF (ITRAC .EQ. 0) THEN
            IMOD = 1
          ENDIF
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
        IMPRES(11,2) = 'JOB TITLE ?      '
        WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(CTITRE)
        CALL TITRE(CTITRE)
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '20' ) THEN
         DO 33 J=1,NBRESD
            IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,3140) ' --  FILE ALREADY USED    :          ',
     +            NOMMAI(J)
            ELSE
            WRITE (IMPRIM,3140) ' --  FICHIER DEJA TRAITE  :          ',
     +            NOMMAI(J)
            END IF
   33    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. MAIL   ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. MAIL ?'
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
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '50' ) THEN
         IMPRES(1,1) = 'MAILLAGE                            '
         IMPRES(1,2) = 'MESH                                '
         IMPRES(2,1) = '     RIEN                    : 0    '
         IMPRES(2,2) = '     NOTHING                 : 0    '
         IMPRES(3,1) = '     TRIANGULATION           : 1    '
         IMPRES(3,2) = '     TRIANGULATION           : 1    '
         IMPRES(4,1) = '     CONTOUR GEOMETRIQUE     : 2    '
         IMPRES(4,2) = '     GEOMETRICAL BOUNDARY    : 2    '
         IMPRES(5,1) = '     FRONTIERE REFERENCEE    : 3    '
         IMPRES(5,2) = '     REFERENCED BOUNDARY     : 3    '
         IMPRES(6,1) = '     SHRINK                  : 4  ? '
         IMPRES(6,2) = '     SHRINK                  : 4  ? '
         WRITE (IMPRIM,1060) (IMPRES(I,ILANG+1),I=1,6)
         NOPMAX = 4
         CALL LIBENT(NOPTRA(1))
         NOPTRA(1) = MAX( 0      , NOPTRA(1) )
         NOPTRA(1) = MIN( NOPMAX , NOPTRA(1) )
         IF ( NOPTRA(2) .EQ. 1 ) THEN
            IMPRES(1,1) = ' MAILLAGE DEFORME                   '
            IMPRES(1,2) = ' DEFORMED MESH                      '
            WRITE (IMPRIM,1060) (IMPRES(I,ILANG+1),I=1,6)
            CALL LIBENT(NOPTRA(7))
            NOPTRA(7) = MAX( 0      , NOPTRA(7) )
            NOPTRA(7) = MIN( NOPMAX , NOPTRA(7) )
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '56' ) THEN
C        ---   CHOIX DES REFERENCES  ---
  463       IMPRES(1,1) = ' SUR TOUTES LES REFERENCES  : 0  '
            IMPRES(1,2) = ' ON ALL REFERENCES          : 0  '
            IMPRES(2,1) = ' PARTOUT                    : 1  '
            IMPRES(2,2) = ' EVERYWHERE                 : 1  '
            IMPRES(3,1) = ' SUR DES REFERENCES         : 2  '
            IMPRES(3,2) = ' ON SOME REFERENCES         : 2  '
            WRITE(IMPRIM,6001) (IMPRES(II,ILANG+1) , II =1 ,3)
            CALL LIBENT(INDIC1)
            IF (INDIC1 .EQ. 0) THEN
              INDIC(1) = -1
              GOTO 5004
            ELSE IF ( INDIC1 .EQ. 1) THEN
              INDIC(1) = 0
              GOTO 5004
            ELSE IF ( INDIC1 .EQ. 2) THEN
  461          IMPRES(1,1) = ' NOMBRE DE REFERENCES CHOISIES '
               IMPRES(2,1) = ' NUMBER OF REFERENCES CHOSEN   '
               WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
               CALL LIBENT(INDIC(1))
             IF (INDIC(1) .LT. 0 .OR. INDIC(1) .GT. NBREF -1) GOTO 461
               DO 462 II = 1 , INDIC(1)
                 IMPRES(1,1) = ' NUMERO '
                 IMPRES(2,1) = ' NUMBER '
                 WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
                 CALL LIBENT(INDIC(II+1))
  462         CONTINUE
              GOTO 5004
            ELSE
              GOTO 463
            ENDIF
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
         IF ( NUM .GE. 4
     +      .OR.  NOPTRA(1) .EQ. 3  .OR.  NOPTRA(2) .EQ. 3 ) THEN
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
            CALL LIBENT( NOPTRA(4) )
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '80' ) THEN
C        ---   DEFINIR LE TRAIT   ---
         IMPRES(2,1) = ' CONTINU  : 1  --   POINTILLE : 2   '
         IMPRES(2,2) = ' SOLID    : 1  --   DOTTED  : 2   '
         IMPRES(3,1) = ' TIRETE   : 3  --   MIXTE     : 4 ? '
         IMPRES(3,2) = ' DASHED     : 3  --   MIXED   : 4 ? '
         IF ( NOPTRA(1) .NE. 0 ) THEN
            IMPRES(1,1) = ' MAILLAGE                           '
            IMPRES(1,2) = ' MESH                               '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(5) = ITRAIT - 1
         END IF
         IF ( NOPTRA(2) .EQ. 1 ) THEN
            IMPRES(1,1) = ' DEFORMEE                           '
            IMPRES(1,2) = ' DEFORMATION                        '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(6) = ITRAIT - 1
         ELSE IF ( NOPTRA(2) .EQ. 2 ) THEN
            IMPRES(1,1) = ' ISOVALEURS                         '
            IMPRES(1,2) = ' ISOVALUES                          '
            WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
            CALL LIBENT( ITRAIT )
            IF ( ITRAIT .GT. 4 ) ITRAIT = 1
            IF ( ITRAIT .LT. 1 ) ITRAIT = 1
            NOPTRA(6) = ITRAIT - 1
         ELSE IF ( NOPTRA(2) .EQ. 3 ) THEN
            IMPRES(1,1) = ' FLECHES (VITESSES)                 '
            IMPRES(1,2) = ' ARROWS (VELOCITY)                  '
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
         IMPRES(11,1)=' NOM DE LA S.D. B ?     '' ''->QUITTER'
         IMPRES(11,2)=' NAME OF D.S. B ?       '' ''->QUIT'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICB)
         LL=LONGG(FICB)
         IF(LL.EQ.0)THEN
           WRITE(IMPRIM,*)' BLANK NAME: GO BACK TO MAIN CHOICE'
           ITRAC=0
           NOPTRA(2)=0
           IMOD=1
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
         REWIND (NFB(NUMBER))
         IMOD = 1
         GO TO 5000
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
         IMOD = 1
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
        GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '28' ) THEN
C        ---   CAS D'UNE FLECHE    ---
         IMPRES(1,1) = ' EXTREMITE OUVERTE , NORMALISEE : -1'
         IMPRES(1,2) = ' EXTREMITY OPEN , NORMALISED    : -1'
         IMPRES(2,1) = ' EXTREMITE FERMEE , NORMALISEE  :  1'
         IMPRES(2,2) = ' EXTREMITY CLOSED , NORMALISED  :  1'
         IMPRES(3,1) = ' EXTREMITE OUVERTE , FIXE       : -2'
         IMPRES(3,2) = ' EXTREMITY OPEN , FIXED         : -2'
         IMPRES(4,1) = ' EXTREMITE FERMEE , FIXE        :  2'
         IMPRES(4,2) = ' EXTREMITY CLOSED , FIXED       :  2'
   30    WRITE (IMPRIM,6001) (IMPRES(I,ILANG+1),I=1,4)
         CALL LIBENT( IFLEC )
         IF (ABS(IFLEC) .NE. 1 .AND. ABS(IFLEC) .NE. 2) GOTO 30
         IF (ABS(IFLEC) .EQ. 2)  THEN
            IMPRES(11,1) = ' TAILLE DE L''EXTREMITE DE LA FLECHE '
            IMPRES(11,2) = ' LENGTH OF ARROW END                ?'
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBRSP(VMIN)
         ENDIF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '29' ) THEN
C        ---   CAS D'UNE FLECHE    ---
         IMPRES(11,1) = ' LONGUEUR MAXI EN CM.             ? '
         IMPRES(11,2) = ' MAX LENGHT IN CM.                ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBRSP( FLECHE )
         SHRINK = MIN ( 10. , FLECHE )
         SHRINK = MAX ( .1  , FLECHE )
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '36' ) THEN
         IF ( ABS( NOPTRA(2)) .NE. 3 ) GOTO 5004
         NOPTRA(2)=ABS(NOPTRA(2))
         TRACFL = .NOT.TRACFL
         GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '37' ) THEN
        IF (NOPTRA(2) .NE. 4) GOTO 5000
        CALL INQCUR(FCUR)
        IF (FCUR ) THEN
         IF (IDFCOU .EQ. 0) THEN
            IDFCOU = 1
            IMPRES(9,1) = ' VALEUR DE LA COUPE X1,Y1 : X2,Y2 ? '
            IMPRES(9,2) = ' VALUE OF THE CUT   X1,Y1 : X2,Y2 ? '
            WRITE (IMPRIM,6001) IMPRES(9,ILANG+1)
            DO 112 I =1 ,4
  112         CALL LIBRSP(VALEUR(I))
         ELSE
           IDFCOU = 0
         ENDIF
       ENDIF
       GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '38' ) THEN
        IF (NOPTRA(2) .NE. 4) GOTO 5000
  111    IMPRES(9,1)  = ' FIN DU CHOIX  : 0'
         IMPRES(9,2)  = ' END OF CHOICE : 0'
         IMPRES(10,1) = ' INCONNUE   : '
         IMPRES(10,2) = ' UNKNOWN    : '
         IMPRES(8,1)  = ' MNEMO.   : '
         IMPRES(8,2)  = ' MNEMO.   : '
         IMPRES(11,1) = ' COUPE NUMERO  : '
         IMPRES(11,2) = ' CUT NUMBER    : '
         WRITE (IMPRIM,6001) IMPRES(9,ILANG+1)
         DO 113 I = 1 , NBCOUP
         NDT1 = NDLCOU(I)/100
         NDT2 = NDLCOU(I) -100*NDT1
         INTER = MNEMO(NDT2,MNEMON,0)
         WRITE (IMPRIM,6013) IMPRES(11,ILANG+1),I,IMPRES(10,ILANG+1),
     +          NDT1,IMPRES(8,ILANG+1),MNEMON
  113   CONTINUE
         IMPRES(11,1) = ' NUMERO DE LA COUPE, DE L''INCONNUE'
         IMPRES(10,1) = ' ET MNEMO OU 0   ?'
         IMPRES(11,2) = ' ENTER NUMBER OF CUT,UNKNOW AND'
         IMPRES(10,2) = ' MNEMO OR 0  ?'
         WRITE (IMPRIM,6004) IMPRES(11,ILANG+1),IMPRES(10,ILANG+1)
         CALL LIBENT ( N )
         IF (N .EQ. 0) GOTO 5004
         CALL LIBENT ( NDT1 )
  115    CALL LIBMAJ( MNEMON)
         IF (N .GT. NBCOUP .OR. N .LT. 1 ) THEN
            IF (ILANG .EQ. 0) THEN
              WRITE(IMPRIM,6017)
            ELSE
              WRITE(IMPRIM,6018)
            ENDIF
            GOTO 111
         ENDIF
         IF (NDT1  .LE. 0 .OR. NDT1 .GT. NINCFV) THEN
            CALL BIP(1)
            IF (ILANG .EQ. 0) THEN
              WRITE(IMPRIM,6017)
            ELSE
              WRITE(IMPRIM,6018)
            ENDIF
            GOTO 111
         ENDIF
         IF (MNEMON .EQ. '?') THEN
            INTER = MNEMO(NDT2,MNEMON,-1)
            IMPRES(11,1) = ' NOM DU MNEMONIQUE '
            IMPRES(11,2) = ' NAME OF THE MNEMO '
            WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
            GOTO 115
         ENDIF
         INTER = MNEMO(NDT2,MNEMON,1)
         IF ( INTER .EQ. 0) THEN
            CALL BIP(1)
            IMPRES(11,1) = ' NOM DU MNEMONIQUE '
            IMPRES(11,2) = ' NAME OF THE MNEMO '
            WRITE(IMPRIM,6001) IMPRES(11,ILANG+1)
            GOTO 115
         ENDIF
         NDLCOU(N) = 100 * NDT1 + NDT2
         GO TO 111
      ELSE IF ( OUINON(1:2) .EQ. '39' ) THEN
        IF (NOPTRA(2) .NE. 4) GOTO 5000
C        ---   CAS D'UNE COUPE    ---
         IMPRES(1,1) = ' 1 -- VALEURS DU CHAMP     : VC      '
         IMPRES(1,2) = ' 1 -- FIELD OF VALUES      : VC      '
         IMPRES(2,1) = ' 2 -- DERIVEE EN X         : DX      '
         IMPRES(2,2) = ' 2 -- DERIVATIVE IN X      : DX      '
         IMPRES(3,1) = ' 3 -- DERIVEE EN Y         : DY      '
         IMPRES(3,2) = ' 3 -- DERIVATIVE IN Y      : DY      '
         IMPRES(4,1) = ' 4 -- MODULE DU GRADIENT   : GR      '
         IMPRES(4,2) = ' 4 -- GRADIENT MODULUS     : GR      '
         IMPRES(5,1) = ' 5 -- ALPHA * DX           : ADX     '
         IMPRES(5,2) = ' 5 -- ALPHA * DX           : ADX     '
         IMPRES(6,1) = ' 6 -- ALPHA * DY           : ADY     '
         IMPRES(6,2) = ' 6 -- ALPHA * DY           : ADY     '
         IMPRES(7,1) = ' 7 -- ALPHA * GRADIENT     : AGR     '
         IMPRES(7,2) = ' 7 -- ALPHA * GRADIENT     : AGR     '
C         IMPRES(8,1) = ' 8 -- FONCTION UTILISATEUR : FU      '
C         IMPRES(8,2) = ' 8 -- USER FUNCTION       : FU      '
         DO 100 I = 1 , NCOUP
  100      WRITE (IMPRIM,6001) IMPRES(I,ILANG+1)
         IMPRES(11,1) = ' NOMBRE DE COUPES                 ? '
         IMPRES(11,2) = ' NUMBER OF CUTS                   ? '
  101    WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT(NBCOUP)
         IF ( (NBCOUP .GT. NCOUP ) .OR. (NBCOUP .LT.1)) GOTO 101
         IMPRES(11,1) = ' NUMERO DE LA COUPE  '
         IMPRES(11,2) = ' NUMBER OF THE CUT   '
         NOMCOU = ' '
         DO 102 I = 1 ,NBCOUP
  103      WRITE(IMPRIM,6002) IMPRES(11,ILANG+1),I
           CALL LIBENT(NTYCOU(I))
           IF (NTYCOU(I) .GT.NCOUP .OR. NTYCOU(I) .LT.1) GOTO 103
           K = 5*(I-1) + 1
           K1 = 5*I
           NOMCOU(K:K1) = NMECOU(NTYCOU(I))//'  '
  102    CONTINUE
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
         GO TO 5004
      ELSE
C        ---   MAUVAIS CHOIX :
         IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '
         IMPRES(1,2) = ' CHOICE NOT AVAILABLE : TYPE AGAIN   '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         GO TO 5004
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
C
C    ------ CAS D'UNE COUPE ET D'UN TERMINAL ALPHANUMERIQUE---
C
         IF (NOPTRA(2) .EQ. 4) THEN
           IMPRES(11,1) = ' EXTR. DE LA COUPE: X,Y MIN:X,Y MAX ?'
           IMPRES(11,2) = ' EXTR. OF THE CUT : X,Y MIN:X,Y MAX ?'
           WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
             DO 105 I = 1 ,4
  105          CALL LIBRSP(VALEUR(I))
         END IF
      END IF
      NFMAI1 = 0
      NFCOO1 = NFCOOR(NUMBER)
      NUMNO = NUMBER
      NFICC = 0
      IF (IMOD .EQ. 1 .AND. IPAS .EQ. 2 ) IPAS = 3
      CALL TRMACO(M,M,M,IPAS,NFMAI1,NIMAIL,NFCOO1,NICOOR,
     +               NFB,NIB,NOPTRA,VALEUR,INDIC,SPECTR,
     +               VALIMP,COLIMP)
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
