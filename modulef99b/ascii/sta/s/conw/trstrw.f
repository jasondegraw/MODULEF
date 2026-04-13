       SUBROUTINE TRSTRW(M,XM,DM,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRSTRE ( DESSIN DE MAILLAGE 2D  ET DE CONTRAINTES )
C  ---
C        POUR APOLLO , TEKTRO , BENSON OU AUTRE ( UTILISE F3D )
C  IN :
C  ---
C  M,XM,DM : LE SUPER TABLEAU
C  IPAS    : 1 : PREMIER APPEL
C            2 : NOUVEL APPEL AVEC UNE SD DIFFERENTE
C            3 : NOUVEL APPEL AVEC UN MASQUE DIFFERENT
C            4 : FIN ET SAUVEGARDE EVENTUELLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL. GEORGE B. MULLER E. SALTEL INRIA 1986 - 1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NBREF = 100)
      CHARACTER*72 FICMAC(2),NOMMAI(10),FICB,NOMB(10),NOMCOO(10),NOMSD
      CHARACTER*4 OUINON,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1,KINFO*80,
     +             CTITRE*80
      LOGICAL ITEST,ISORT,FCUR
      INTEGER PILE,COLIMP(0:10),SPECTR
      DIMENSION NOPTRA(8),NOPXXX(8),NZCOOR(19),NZMAIL(67),NZTAE(22),
     +          NFB(10),NIMAIL(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10),VALIMP(10),VALEUR(200)
      DIMENSION M(*),XM(*),INDIC(200),NUMREF(NBREF)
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
      COMMON/ COMSNU /SEUILP(5),COHES(5),FRICTI(5),XNU(3,10),NEPLAS
 2000 FORMAT('  %% ERREUR TRSTRW : MAUVAIS NOM DE FICHIER OU ',
     +       'FICHIER ',I2,' DEJA ATTACHE : ',A)
 2001 FORMAT('  %% ERROR TRSTRW : WRONG NAME OF THE FILE OR ',
     +       'FILE ',I2,' ALREADY CONNECTED : ',A)
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1080 FORMAT(1X,A,' : '/A/A/A)
 1100 FORMAT('  -- CAS DE CHARGE A DESSINER ( ENTRE 1 ET NDSM ) ? ')
 1101 FORMAT('  -- LOAD CASE TO PLOT ( FROM 1 TO NDSM )  ?        ')
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
 2010 FORMAT(1X,A/A/A/A/A/A)
 3140 FORMAT(A37,A)
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6002 FORMAT(A)
 6003 FORMAT(A21,A)
 6004 FORMAT(A,2(G15.7)/1X,78('-'))
 6006 FORMAT(A,A/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
 6008 FORMAT(A,3(G15.7)/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
 6010 FORMAT(' -- TRACE : 0 ,  ETAT ACTUEL : VOIR , FINIR : FIN ',/
     +       ' --         OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- PLOT  : 0 , CURRENT STATUS : VIEW , END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?')
 6014 FORMAT('  ** ERREUR TRMACW: LE CAS 3D EST TRAITE PAR TRS3XX')
 6015 FORMAT('  ** ERROR TRMACW: THE 3D CASE IS TREATED BY TRS3XX')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NDES   = 0  
      IOK    = 1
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
      NOPTRA(2) = 0
      ITYPE = 0
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      LUXE   = 0
      NUMREF(1) = 0
      DO 2 I=1,10
         NOMMAI(I) = ' '
         NOMCOO(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
C     ---   INITIALISATIONS POUR UN TRACE DES CONTRAINTES :
         IELEM  = 1 
         IPAS10 = 0
         LINDIC = 1
         NDSMT  = 1
         IEQUI  = 1
         FLECHE = 2.
         SHRINK = .8
         RAPORT = 1.
         IFLEC  = -1  
         NDSD   = 0
C        XNU SERT EN D.P. ( NU ) OU EN PLASTICITE 
C        ON INITIALISE A UNE VALEUR BIDON 
         DO 5 J=1,5
            XNU(1,J)   = -1.2345
            XNU(2,J)   = -1.2345
            XNU(3,J)   = -1.2345 
            XNU(1,J+5) = -1.2345
            XNU(2,J+5) = -1.2345
            XNU(3,J+5) = -1.2345
            SEUILP(J)  = -1.2345 
            COHES(J)   = -1.2345 
            FRICTI(J)  = -1.2345 
    5    CONTINUE
C     ---   INITIALISATIONS POUR UN TRACE D'ISOVALEURS :
         IELEM  = 1
         LINDIC = 1
         IEQUI  = 1
         SPECTR = 1
         NEQUI  = 20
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
      IF ( KFLAGM .NE. 0 .AND. KFLAGC .NE. 0  ) THEN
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
         LONGC = MIN( LEN(FICMAC(2)) + 6 , 72 )
         IF (ITYPE .EQ. 0) THEN
           IMPRES(1,1) = 'MAILLAGE SEUL                       '
           IMPRES(1,2) = 'MESH ONLY                           '
         ELSE IF (ITYPE .EQ. 1) THEN
           IMPRES(1,1) = 'MAILLAGE ET CONTRAINTES             '
           IMPRES(1,2) = 'MESH AND STRESSES                   '
         ELSE IF (ITYPE .EQ. 2) THEN
           IMPRES(1,1) = 'MAILLAGE ET TEMPERATURE             '
           IMPRES(1,2) = 'MESH AND TEMPERATURE                '
         ELSE IF (ITYPE .EQ. 3)THEN
           IMPRES(1,1) = 'MAILLAGE ET FLUX                    '
           IMPRES(1,2) = 'MESH AND FLUX                       '
         ENDIF
         IMPRES(11,1) = ' | 10 | TYPE DU DESSIN            | '
         IMPRES(11,2) = ' | 10 | PLOT TYPE                 | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
         IMPRES(11,1) = ' | 11 | NUMERO DU PERIPHERIQUE    | '
         IMPRES(11,2) = ' | 11 | DEVICE NUMBER             | '
         WRITE (IMPRIM,6009) IMPRES(11,ILANG+1) ,ITERM
         IMPRES(11,1) = ' | 12 | TITRE DU DESSIN           | '
         IMPRES(11,2) = ' | 12 | PLOT TITLE                | '
         CTITRE = KINFO('TITRE')
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1), CTITRE
         IMPRES(11,1) = ' | 20 | S.D. MAIL A DESSINER      | '
         IMPRES(11,2) = ' | 20 | D.S. MAIL TO PLOT         | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICMAC(1)(1:LONGM)
         IMPRES(11,1) = ' | 20 | S.D. COOR A DESSINER      | '
         IMPRES(11,2) = ' | 20 | D.S. COOR TO PLOT         | '
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICMAC(2)(1:LONGC)
         LONGB = MIN( LEN(FICB) + 6 , 72 )
         IF (ITYPE .NE. 0) THEN
          IMPRES(11,1) = ' | 21 | S.D. TAE UTILISEE         | '
          IMPRES(11,2) = ' | 21 | D.S. TAE USED             | '
          WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),FICB(1:LONGB)
          IMPRES(11,1) = ' | 24 | CAS DE CHARGE             | '
          IMPRES(11,2) = ' | 24 | LOAD CASE                 | '
          WRITE (IMPRIM,6009) IMPRES(11,ILANG+1), NDSMT
         ENDIF
         IF (ITYPE .EQ. 1) THEN
          IMPRES(11,1) = ' | 33 | CRITERE A TRACER          | '
          IMPRES(11,2) = ' | 33 | CRITERIUM TO PLOT         | '
          IMPRES(1,1) = ' CONTRAINTES PRINCIPALES            '
          IMPRES(1,2) = ' PRINCIPAL STRESSES                 '
          IMPRES(2,1) = ' CRITERE DE TRESCA                  '
          IMPRES(2,2) = ' TRESCA''S CRITERIUM                 '
          IMPRES(3,1) = ' CRITERE DE VON MISES               '
          IMPRES(3,2) = ' VON MISES''S CRITERIUM              '
          IMPRES(4,1) = ' ZONE PLASTIQUE VON-MISES           '
          IMPRES(4,2) = ' VON-MISES''S PLASTIC ZONE           '
          IMPRES(5,1) = ' ZONE PLASTIQUE DRUCKER-PRAGER      '
          IMPRES(5,2) = ' DRUCKER-PRAGER''S PLASTIC ZONE      '
          WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IEQUI,ILANG+1)
          IF ( NOPTRA(2) .EQ. 1 ) THEN 
            IOK = 1 
            IMPRES(11,1) = ' | 28 | EXTREMITE DES FLECHES     | '
            IMPRES(11,2) = ' | 28 | ARROW ENDS                | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),IFLEC
            IMPRES(11,1) = ' | 29 | FLECHE MAXI EN CM.        | '
            IMPRES(11,2) = ' | 29 | BIGEST ARROW IN CM.       | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),FLECHE
          ELSE
            IMPRES(11,1) = ' | 27 | DENSITE DES HACHURES      | '
            IMPRES(11,2) = ' | 27 | HASHING DENSITY           | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),RAPORT
            IMPRES(11,1) = ' | 41 | TYPE DE COMPORTEMENT      | '
            IMPRES(11,2) = ' | 41 | TYPE OF BEHAVIOR          | '
            IF ( NOPTRA(7) .EQ. 0 ) THEN 
               IOK = 1
               IMPRES(1,1) = ' CONTRAINTES PLANES'
               IMPRES(1,2) = ' PLANE STRESSES    '
            ELSE IF ( ABS( NOPTRA(7) ) .EQ. 1 ) THEN 
               IOK = 0
               IMPRES(1,1) = ' DEFORMATIONS PLANES'
               IMPRES(1,2) = ' PLANE STRAINS      '
            END IF
            WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
            IF (NOPTRA(2) .EQ. 4) THEN
               IMPRES(11,1) = ' | 43 | SEUIL DE PLASTICITE       | '
               IMPRES(11,2) = ' | 43 | PLASTICITY THRESHOLD      | '
               WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),SEUILP(1) 
               IOK = 1 
               IF ( SEUILP(1) .EQ. - 1.2345 ) THEN
                  IOK = 0 
                  IMPRES(1,1) = ' A DEFINIR ( CONSTANT PAR SD )  | '
                  IMPRES(1,2) = ' TO BE INPUT ( CONSTANT PER SD )| '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
               END IF
            ELSE IF (NOPTRA(2) .EQ. 5) THEN
               IMPRES(11,1) = ' | 43 | COHESION ET ANGLE FRICTION| '
               IMPRES(11,2) = ' | 43 | COHESION, FRICTIONAL ANGLE| '
               WRITE (IMPRIM,6004) IMPRES(11,ILANG+1),COHES(1),
     +                                                FRICTI(1)  
               IOK = 1
               IF ( COHES(1) .EQ. -1.2345 
     +         .OR. FRICTI(1) .EQ. -1.2345 ) THEN 
                  IOK = 0 
                  IMPRES(1,1) = ' A DEFINIR ( CONSTANT PAR SD )  | '
                  IMPRES(1,2) = ' TO BE INPUT ( CONSTANT PER DS )| '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
               END IF
            ELSE IF ( ABS( NOPTRA(7) ) .EQ. 1 ) THEN  
               IOK = 1
               IMPRES(11,1) = ' | 42 | TYPE DE MATERIAU          | '
               IMPRES(11,2) = ' | 42 | MATERIAL TYPE             | '
               IF ( NOPTRA(7) .EQ. 1 ) THEN
                  IMPRES(1,1) = ' ISOTROPE    '
                  IMPRES(1,2) = ' ISOTROPIC   '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
                  IMPRES(11,1) = ' | 43 | COEFFICIENT DE POISSON    | '
                  IMPRES(11,2) = ' | 43 | POISSON''S RATIO           | '
                  DO 431 J=1,NDSD
                     IF ( XNU(1,J) .EQ. -1.2345 ) THEN 
                     IOK = 0
                     IMPRES(1,1) = ' A DEFINIR ( CONSTANT PAR SD )  | '
                     IMPRES(1,2) = ' TO BE INPUT ( CONSTANT PER SD )| '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
                     ELSE
                     WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),XNU(1,J)
                     END IF 
  431             CONTINUE
               ELSE IF ( NOPTRA(7)  .EQ. -1 ) THEN
                  IMPRES(1,1) = ' ORTHOTROPE  '
                  IMPRES(1,2) = ' ORTHOTROPIC '  
                  IOK = 1 
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
                  IMPRES(11,1) = ' | 43 | COEFFICIENTS DE POISSON   | '
                  IMPRES(11,2) = ' | 43 | POISSON''S RATIOS          | '
                  DO 432 J=1,NDSD
                     IF ( XNU(2,J) .EQ. -1.2345 
     +               .OR. XNU(3,J) .EQ. -1.2345 ) THEN 
                     IOK = 0
                     IMPRES(1,1) = ' A DEFINIR ( CONSTANT PAR SD )    '
                     IMPRES(1,2) = ' TO BE INPUT ( CONSTANT PER DS )  '
               WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
                     ELSE
               WRITE (IMPRIM,6004) IMPRES(11,ILANG+1),XNU(2,J),XNU(3,J)
                     END IF 
  432            CONTINUE
               END IF
            END IF
           END IF
         ELSE IF (ITYPE .EQ. 2) THEN
C
C           TEMPERATURE
C
           CALL IMPISO(NDT,SPECTR,NOPTRA,IEQUI,NEQUI,0)
         ELSE IF (ITYPE .EQ. 3) THEN
C
C        FLUX
C
            IMPRES(11,1) = ' | 28 | EXTREMITE DES FLECHES     | '
            IMPRES(11,2) = ' | 28 | ARROW ENDS                | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),IFLEC
            IMPRES(11,1) = ' | 29 | FLECHE MAXI EN CM.        | '
            IMPRES(11,2) = ' | 29 | BIGEST ARROW IN CM.       | '
            WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),FLECHE
            IMPRES(11,1) = ' | 56 | VISUALISATION DU FLUX     | '
            IMPRES(11,2) = ' | 56 | VISUALISATION OF FLUX     | '
            IMPRES(1,1)  = ' SUR LES  REFERENCEES             '
            IMPRES(1,1)  = ' ON ALL REFERENCES                '
            IMPRES(2,1)  = ' PARTOUT                          '
            IMPRES(2,2)  = ' EVERYWHERE                       '
            IMPRES(3,1)  = ' SUR  CERTAINES FRONTIERES        '
            IMPRES(3,2)  = ' ON  SOME  BOUNDARIES             '
            INDIC1 = NUMREF(1)
            IF (INDIC1 .LT. 0 ) INDIC1 = 1
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(INDIC1+2,ILANG+1)
         ENDIF
C
C        LEGENDE GENERALE
C
         CALL  IMPGEN(IETAI,TAILLE,LUXE,NOPTRA,SHRINK,IELEG,1)
C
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
      DO 21 I=1,NBRESD
         IF ( FICB .EQ. NOMB(I) ) THEN
C           ---   FICHIER RETROUVE   ---
            NUMBER = I
            GO TO 22
         END IF
   21 CONTINUE
   22 CONTINUE
      IF ( KFLAGM .EQ. 0 ) THEN
C        ---   LE FICHIER EST NOUVEAU   ---
         CALL TRUNIT (NFMAIL)
         CALL OUVRIR(NFMAIL,FICMAC(1),'OLD,UNFORMATTED',0,IOSTA1)
         NUMBER = NBRESD + 1
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR TRSTRW : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRSTRW : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6002) IMPRES(11,ILANG+1),'MAIL'
            STOP
         END IF
         NOMMAI(NUMBER) = FICMAC(1)
      END IF
      IF ( KFLAGC .EQ. 0 ) THEN
         CALL TRUNIT (NFCOO)
         CALL OUVRIR(NFCOO,FICMAC(2),'OLD,UNFORMATTED',0,IOSTA2)
         NUMBER = NBRESD + 1
         NFCOOR(NUMBER) = NFCOO
         IF ( NUMBER .GT. 10 ) THEN
            IMPRES(11,1) = ' %% ERREUR TRSTRW : 10 S.D. MAXI    '
            IMPRES(11,2) = ' %% ERROR TRSTRW : 10 D.S. AT MOST  '
            WRITE (IMPRIM,6002) IMPRES(11,ILANG+1),'COOR'
            STOP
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
      CALL SDREST(M,'MAIL',NFMAIL,NIVMAI,NZMAIL,67,NCMAIL,IAMAIL)
      IAN0 = M( IAMAIL + 2 )
      IAN2 = M( IAMAIL + 8 ) 
      IAN3 = M( IAMAIL + 11 ) 
      NDSD = M( IAN3 + 3 )
      DO 4 K=1,20
C     IFIL DE 1 A 20 REPRESENTE LE COMMON TRAVA1
         IFIL(K) = M( IAN0 + K - 1 )
    4 CONTINUE
      NDIM = M( IAN2 )
      IF (NDIM .NE. 2) THEN
        IF (ILANG .EQ. 0) THEN
          WRITE(IMPRIM,6014)
         ELSE
          WRITE(IMPRIM,6015)
         ENDIF
      ENDIF
      IF (KFLAGM .EQ. 0) CLOSE(NFMAIL)
      KFLAGM = NUMBER
C     -- RECHERCHE D'UN NIVEAU LIBRE
      IF (KFLAGC .EQ. 0) THEN
        CALL NIVLIB(M,'COOR',NIVCOO,1)
        NICOOR(NUMBER) = NIVCOO
      ENDIF
      WRITE(IMPRIM,3000) IMPRES(1,ILANG+1)(1:15),'COOR',
     +                      IMPRES(2,ILANG+1)(1:17),
     +                      NUMBER,IMPRES(3,ILANG+1)
      CALL SDREST(M,'COOR',NFCOO,NIVCOO,NZCOOR,19,NCCOOR,IACOOR)
      KFLAGC = NUMBER
      GOTO 5000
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
         IF ( IOK .EQ. 1 ) THEN
            IF ( IMOD .EQ. 0 ) IDEP = 0
            IF ( PILE(NUMBER) .EQ. 0 ) IDEP = 1
            GO TO 45 
         ELSE 
            OUINON(1:1) = 'V'
            GO TO 5000
         END IF
      ELSE IF  ( OUINON(1:1) .EQ. 'S' .OR. OUINON(1:1) .EQ. 'V' ) THEN
         GOTO 5000
      ELSE IF  ( OUINON(1:1) .EQ. 'E' .OR. OUINON(1:1) .EQ. 'F' ) THEN
         IPAS= 4
         CALL ENDDEV(ABS(ITERM))
         GOTO 46
      END IF
      IF ( OUINON(1:2) .EQ. '10' ) THEN
  261    IMPRES(1,1)  = ' MAILLAGE SEUL                 : 0  '
         IMPRES(1,2)  = ' MESH ONLY                     : 0  '
         IMPRES(2,1)  = ' CONTRAINTES                   : 1  '
         IMPRES(2,2)  = ' STRESSES                      : 1  '
         IMPRES(3,1)  = ' TEMPERATURES                  : 2  '
         IMPRES(3,2)  = ' TEMPERATURE                   : 2  '
         IMPRES(4,1)  = ' FLUX                          : 3  '
         IMPRES(4,2)  = ' FLUX                          : 3  '
         WRITE (IMPRIM,6001) (IMPRES(I,ILANG+1),I=1,4)
         CALL LIBENT( ITYPE )
         IF (ITYPE .LT.0 .OR. ITYPE .GT. 3 ) GOTO 261
         IF (ITYPE .LE. 1) NOPTRA(2) = ITYPE
         IF (ITYPE .EQ. 0) GOTO 5004
         OUINON(1:2) = '21'
         GO TO 5001
      ELSE IF ( OUINON(1:2) .EQ. '21' ) THEN 
         IPAS10 = 1 
  351    CONTINUE
         IMPRES(11,1) = ' NOM DU FICHIER DE LA S.D. TAE       ? '
         IMPRES(11,2) = ' NAME OF FILE CONTAINING D.S. TAE''S  ? '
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
         CALL NIVLIB(M,'TAE ',NIB(NUMBER),1)
         NIVTAE = NIB(NUMBER)
         NFTAE = NFB(NUMBER)
         CALL SDREST(M,'TAE ',NFTAE,NIVTAE,NZTAE,22,NCTAE,IATAE)
         IMOD = 1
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
         IMPRES(11,2) = ' NAME OF THE FILE OF THE D.S. COOR ?'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBCAR(FICMAC(2))
         GO TO 5003
C
      ELSE IF ( OUINON(1:2) .EQ. '45' .OR. OUINON(1:2) .EQ. '46' .OR.
     +          OUINON(1:2) .EQ. '25' .OR. OUINON(1:2) .EQ. '71' .OR.
     +          OUINON(1:2) .EQ. '72' .OR. OUINON(1:2) .EQ. '26' .OR.
     +          OUINON(1:2) .EQ. '34' .OR. OUINON(1:2) .EQ. '32' ) THEN
C
C        ACTION SUR LES ISOVALEURS
C
        CALL  VALISO(OUINON,SPECTR,NEQUI,IEQUI,NOPTRA,VALEUR,VALIMP,
     +                  COLIMP,IMOD,NDT,NINCFV,0)
        GO TO 5004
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
   36    IMPRES(1,1) = ' MAIL : 0 -- COOR : 1 -- TAE : 2  ? '
         WRITE (IMPRIM,6001) IMPRES(1,1)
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
            TYPESD = 'TAE '
            NIVEAU = NIB(NUMBER)
            NOMSD  = NOMB(NUMBER)
            WRITE (OUINON,'(A2,A1,A1)') 'TA',NUMALP(NIVEAU),'%'
         ELSE
            GO TO 36
         END IF
         CALL TROUVE(NTYP,OUINON,IADRES,L19,NUMC,M)
   15    CONTINUE
         IF ( ITYP .EQ. 0 ) THEN
            CALL CNVOIM(NOMSD,TYPESD,IOPT,NUMREC)
         ELSE IF ( ITYP .EQ. 1 ) THEN
            CALL CNVOIC(NOMSD,TYPESD,IOPT,NUMREC,XREC,YREC,ZREC)
         ELSE
            CALL CNVOIT(NOMSD,TYPESD,IOPT,NUMREC)
         END IF
         IF ( IOPT .EQ. 0 ) THEN
   16       CONTINUE
            IF ( ILANG.EQ.1 ) THEN
               CALL REPONT(ILANG,ITEST,' -- END THE JOB               ')
            ELSE
               CALL REPONT(ILANG,ITEST,' -- FINIR                     ')
            END IF
            IF ( .NOT. ITEST ) GO TO 17
            IPAS = 4
            GO TO 46
         END IF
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
     +                   M(IAN4),NUMREC,XREC,YREC,ZREC)
         ELSE IF ( TYPESD .EQ. 'TAE ' ) THEN
            IAN2 = M( IADRES + 8  )
            IAN3 = M( IADRES + 11 )
            IAN4 = M( IADRES + 14 )
            IAN5 = M( IADRES + 17 )
            CALL INFOTA(M,IOPT,TYPESD,NIVEAU,M(IAN2),M(IAN3),M(IAN4),
     +                      M(IAN5),NUMREC)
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
     +      .OR.  NOPTRA(1) .EQ. 3  .OR.  NOPTRA(2) .EQ. 3 ) THEN
               IMPRES(2,1) = '  POUR TOUS NUMEROS  :  0           '
               IMPRES(2,2) = '  FOR ALL NUMBERS     :  0           '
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
         ELSE
C           ---   CAS 3D :
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '80' ) THEN
C        ---   DEFINIR LE TRAIT   ---
         IMPRES(2,1) = ' CONTINU  : 1  --   POINTILLE : 2   '
         IMPRES(2,2) = ' CONTINUOUS : 1  --   DOTTED  : 2   '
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
         IMPRES(1,1) = ' CONTRAINTES                        '
         IMPRES(1,2) = ' STRESSES                           '
         WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
         CALL LIBENT( ITRAIT )
         IF ( ITRAIT .GT. 4 ) ITRAIT = 1
         IF ( ITRAIT .LT. 1 ) ITRAIT = 1
         NOPTRA(6) = ITRAIT - 1
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '23' ) THEN
C        ---   CAS D'UN SHRINK    ---
         IF ( NOPTRA(1).EQ.4 ) THEN
            IMPRES(11,1) = ' COEFFICIENT DE SHRINK            ? '
            IMPRES(11,2) = ' RATIO OF SHRINK                  ? '
            WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
            CALL LIBRSP( SHRINK )
            SHRINK = MIN ( .95 , SHRINK )
            SHRINK = MAX ( .25 , SHRINK )
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '24' ) THEN
C        ---   LE CAS DE CHARGE   ---
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,1101) 
         ELSE
            WRITE (IMPRIM,1100) 
         END IF
         CALL LIBENT( NDSMT )
         IMOD = 1
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '41' ) THEN
C        ---   C.P. OU D.P. ?   ---
         IF ( NOPTRA(7) .EQ. 0 ) THEN
            NOPTRA(7) = 1
         ELSE
            NOPTRA(7) = 0
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '42' ) THEN
C        ---   ISO OU ORTHO  ?  ---
         IF ( NOPTRA(7) .EQ.  1 ) THEN
            NOPTRA(7) = -1.
         ELSE
            NOPTRA(7) = 1.
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '43' ) THEN
C        ---   COEFFICIENT DE POISSON    ---
          IF (NOPTRA(2) .EQ. 4) THEN
              IMPRES(3,1) = ' SEUIL DE PLASTICITE                ?'
              IMPRES(3,2) = ' PLASTICITY THRESHOLD               ?'
              WRITE (IMPRIM,6001) IMPRES(3,ILANG+1)
              CALL LIBRSP( SEUILP(1) )
          ELSE IF (NOPTRA(2) .EQ. 5) THEN
              IMPRES(3,1) = ' CONSTANTE DE COHESION              ?'
              IMPRES(4,1) = ' ANGLE DE FRICTION                  ?'
              IMPRES(3,2) = ' COHESION CONSTANT                  ?'
              IMPRES(4,2) = ' FRICTIONAL ANGLE                   ?'
              WRITE (IMPRIM,6001) IMPRES(3,ILANG+1),IMPRES(4,ILANG+1)
              CALL LIBRSP( COHES(1) )
              CALL LIBRSP( FRICTI(1))
          ELSE IF (NOPTRA(7) .EQ. 1) THEN
              DO 433 J=1,NDSD 
                 IMPRES(3,1) = ' COEFFICIENT DE POISSON (NU)        ?'
                 IMPRES(3,2) = ' POISSON RATIO  (NU)                ?'
                 WRITE (IMPRIM,6001) IMPRES(3,ILANG+1)
                 IF ( ILANG .EQ. 0 ) THEN
                 WRITE (IMPRIM,*) ' SOUS-DOMAINE NUMERO ',J, ' ? ' 
                 ELSE
                 WRITE (IMPRIM,*) ' SUB-DOMAIN NUMBER ',J, ' ? ' 
                 END IF
                 CALL LIBRSP( XNU(1,J) ) 
  433         CONTINUE
          ELSE IF ( NOPTRA(7) .EQ. -1 ) THEN
C         LE CAS ANISOTROPE N'EST PAS TRAITE EN PLASTOELASTICITE 
              DO 434 J=1,NDSD
                 IMPRES(3,1) = ' COEFFICIENT DE POISSON  (NU31)     ?'
                 IMPRES(3,2) = ' POISSON RATIO (NU31)               ?'
                 WRITE (IMPRIM,6001) IMPRES(3,ILANG+1)
                 IMPRES(3,1) = ' COEFFICIENT DE POISSON  (NU32)     ?'
                 IMPRES(3,2) = ' POISSON RATIO (NU32)               ?'
                 WRITE (IMPRIM,6001) IMPRES(3,ILANG+1)
                 IF ( ILANG .EQ. 0 ) THEN
                 WRITE (IMPRIM,*) ' SOUS-DOMAINE NUMERO ',J, ' ? ' 
                 ELSE
                 WRITE (IMPRIM,*) ' SUB-DOMAIN NUMBER ',J, ' ? ' 
                 END IF
                 CALL LIBRSP( XNU(2,J) )
                 CALL LIBRSP( XNU(3,J) ) 
  434         CONTINUE
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '56' ) THEN
C        ---   CHOIX DES REFERENCES  ---
  463       IMPRES(1,1) = ' SUR TOUTES LES REFERENCES  : 0  '
            IMPRES(1,2) = ' ON ALL REFERENCES          : 0  '
            IMPRES(2,1) = ' PARTOUT                    : 1  '
            IMPRES(2,2) = ' EVERYWHERE                 : 1  '
            IMPRES(3,1) = ' SUR DES REFERENCES         : 2  '
            IMPRES(3,2) = ' ON SOME REFERENCES         : 1  '
            WRITE(IMPRIM,6001) (IMPRES(II,ILANG+1) , II =1 ,3)
            CALL LIBENT(INDIC1)
            IF (INDIC1 .EQ. 0) THEN
              NUMREF(1) = -1
              GOTO 5004
            ELSE IF ( INDIC1 .EQ. 1) THEN
              NUMREF(1) = 0
              GOTO 5004
            ELSE IF ( INDIC1 .EQ. 2) THEN
  461          IMPRES(1,1) = ' NOMBRE DE REFERENCES CHOISIES '
               IMPRES(2,1) = ' NUMBER OF REFERENCES CHOSEN   '
               WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
               CALL LIBENT(NUMREF(1))
             IF (NUMREF(1) .LT. 0 .OR. NUMREF(1) .GT. NBREF -1) GOTO 461
               DO 462 II = 1 , NUMREF(1)
                 IMPRES(1,1) = ' NUMERO '
                 IMPRES(2,1) = ' NUMBER '
                 WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
                 CALL LIBENT(NUMREF(II+1))
  462         CONTINUE
              GOTO 5004
            ELSE
              GOTO 463
            ENDIF
      ELSE IF ( OUINON(1:2) .EQ. '33' ) THEN 
         IF ( IPAS10 .EQ. 0 ) THEN
            IMPRES(1,1) = ' PASSEZ D''ABORD PAR LA CLE 10       '
            IMPRES(1,2) = ' PLEASE SELECT KEY 10 FIRST         '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            GO TO 5004
         END IF
         IMPRES(1,1) = ' CONTRAINTES PRINCIPALES       : 1  '
         IMPRES(1,2) = ' MAIN STRESSES                 : 1  '
         IMPRES(2,1) = ' CRITERE DE TRESCA             : 2  '
         IMPRES(2,2) = ' TRESCA''S CRITERIUM            : 2  '
         IMPRES(3,1) = ' CRITERE DE VON MISES          : 3 '
         IMPRES(3,2) = ' VON MISES''S CRITERIUM         : 3 '
         IMPRES(4,1) = ' ZONE PLASTIQUE VON-MISES      : 4 '
         IMPRES(4,2) = ' ZONE PLASTIC VON-MISES        : 4 '
         IMPRES(5,1) = ' ZONE PLASTIC DRUCKER-PRAGER   : 5 ? '
         IMPRES(5,2) = ' ZONE PLASTIC DRUCKER-PRAGER   : 5 ? '
         WRITE (IMPRIM,6001) (IMPRES(I,ILANG+1),I=1,5)
         CALL LIBENT( IEQUI )
         NOPTRA(2) = IEQUI
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '27' ) THEN
         IMPRES(1,1) = ' FACTEUR DE DENSIFICATION         ? '
         IMPRES(1,2) = ' HASHING DENSITY                  ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBRSP(RAPORT)
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '28' ) THEN
C        ---   CAS D'UNE FLECHE    ---
         IMPRES(1,1) = ' EXTREMITE OUVERTE , NORMALISEE : -1'
         IMPRES(1,2) = ' EXTREMITY OPEN , NORMALISED    : -1'
         IMPRES(2,1) = ' EXTREMITE FERMEE , NORMALISEE  :  1'
         IMPRES(2,2) = ' EXTREMITY CLOSE , NORMALISED   :  1'
         IMPRES(3,1) = ' EXTREMITE OUVERTE , FIXE       : -2'
         IMPRES(3,2) = ' EXTREMITY OPEN , FIXED         : -2'
         IMPRES(4,1) = ' EXTREMITE FERMEE , FIXE        :  2'
         IMPRES(4,2) = ' EXTREMITY CLOSE , FIXED        :  2'
   30    WRITE (IMPRIM,6001) (IMPRES(I,ILANG+1),I=1,4)
         CALL LIBENT( IFLEC )
         IF (ABS(IFLEC) .NE. 1 .AND. ABS(IFLEC) .NE. 2) GOTO 30
         IF (ABS(IFLEC) .EQ. 2)  THEN
            IMPRES(11,1) = ' TAILLE DE L''EXTREMITE DE LA FLECHE '
            IMPRES(11,2) = ' LENGHT OF ARROW END               ? '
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
      NFCOO1 = NFCOOR(NUMBER)
      NFTA1  = NFB(NUMBER)
      NUMNO = NUMBER
      IF ( NDIM .EQ. 2 ) THEN
C        ------   CAS 2D   ------
         NFICC = 0
         IF (IMOD .EQ. 1 .AND. IPAS .EQ. 2) IPAS = 3
         IF (ITYPE .EQ. 1) THEN
            CALL TRSTRE(M,M,M,IPAS,NFMAI1,NIMAIL,NFCOO1,NICOOR,
     +               NFTA1,NIB,NOPTRA,INDIC)
         ELSE
            NOPTRA(2) =-ITYPE
            CALL TRFLUX(M,M,M,IPAS,NFMAI1,NIMAIL,NFCOO1,NICOOR,
     +               NFTA1,NIB,NOPTRA,INDIC,ITYPE,NUMREF,VALEUR
     +               ,SPECTR,VALIMP,COLIMP)
         ENDIF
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
