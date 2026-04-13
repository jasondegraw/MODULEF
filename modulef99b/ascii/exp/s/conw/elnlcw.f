      SUBROUTINE ELNLCW(M,XM,DETAIL,PRESS,EFFORT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    APPEL DE PRELA3 ET DE GDEFIN
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,NOMG,NOMPRO*20,NOMSD*4 ,NOMFSD*80
      DIMENSION M(*),XM(*),NFREPR(2),N(1)
      LOGICAL DETAIL,FONEFF,FONPRE,FONDIR
      DOUBLE PRECISION RR,PENAL,EFFORT,PRESS,DERID1
      EXTERNAL EFFORT,PRESS,DIRECT,DOGDN2,DOGDN3,DOGDNP,SECON4,
     +        SECO7P,SECON7,SECON8,GRAB4,GRAB7P,GRAB7,GRAB8,DERID1
  100 FORMAT(1X,15('*')/' APPEL SIMPLIFIE DE PRELA3 ET DE GDEFIN'
     +     /1X,'RESOLUTION DE PROBLEMES D ELASTICITE NONLINEAIRE'
     +    ,' MATRICE DE PRECONDITIONNEMENT PROFIL'
     +     /1X,15('*')/)
  101 FORMAT(1X,'POUR AVOIR DES DETAILS ,QUITTER ELNLXX ET'
     +      /1X,'APPELER HELPXX !!')
  110 FORMAT(' %% ERREUR ELNLCW : REPONSE INCORRECTE '/)
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  150 FORMAT('  PARAMETRE D IMPRESSION (0<IMPRE<11) ?')
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
      FONEFF = .FALSE.
      FONPRE = .FALSE.
      FONDIR = .FALSE.
C
    1 CONTINUE
      WRITE (IMPRIM,101)
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVELN(M,M,NOMFIC,NFIC,DETAIL,IBACK)
C     ------  LE FICHIER DES DONNEES EXISTE  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
    2    CONTINUE
         WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE(IMPRIM,150)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         REWIND NFDATA
         CALL LECTEU(NFDATA)
C
C        1)AFFECTATION ET OUVERTURE DES FICHIERS
C        =====================================
         CALL LIBCAR(NOMG)
         CALL LIBENT(NTYPE)
         CALL LIBENT(MODE)
C
         NOMSD  = 'BDCL'
         NOMFIC = NOMFSD(NOMG,NOMSD)
         NIBDCL = 1
         CALL TRUNIT (NFBDCL)
         CALL OUVRIR(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
C
         NOMSD  = 'AMAT'
         NOMFIC = NOMFSD(NOMG,NOMSD)
         NIAMAT = 1
         CALL TRUNIT(NFAMAT)
         CALL OUVRIR(NFAMAT,NOMFIC,'UNKNOWN,UNFORMATTED',0,IOSTAT)
C
         NOMSD  = 'MATR'
         NOMFIC = NOMFSD(NOMG,NOMSD)
         NIMATR = 2
         CALL TRUNIT(NFMATR)
         CALL OUVRIR(NFMATR,NOMFIC,'UNKNOWN,UNFORMATTED',0,IOSTAT)
C
         NOMSD  = 'BEL '
         NOMFIC = NOMFSD(NOMG,NOMSD)
         NIB    = 1
         CALL TRUNIT(NFB)
         CALL OUVRIR(NFB,NOMFIC,'UNKNOWN,UNFORMATTED',0,IOSTAT)
C
         NOMSD  = 'AUXI'
         NOMFIC = NOMFSD(NOMG,NOMSD)
         CALL TRUNIT(NFAUX)
         CALL OUVRIR(NFAUX,NOMFIC,'UNKNOWN,UNFORMATTED',0,IOSTAT)
C
         NOMSD  = 'REPR'
         NOMFIC = NOMFSD(NOMG,NOMSD)
         CALL TRUNIT(NFREP)
         CALL OUVRIR(NFREP,NOMFIC,'UNKNOWN,UNFORMATTED',0,IOSTAT)
         NFREPR(1) = NFREP
         NFREPR(2) = NFREP
C
         NOMSD  = 'BS  '
         NOMFIC = NOMFSD(NOMG,NOMSD)
         NIBS   = 2
         CALL TRUNIT(NFBS)
         CALL OUVRIR(NFBS,NOMFIC,'UNKNOWN,UNFORMATTED',0,IOSTAT)
C
         CALL LIBENT(IEAXI)
C
C        RESTAURATION DES FONCTIONS INTERPRETEES
C        ---------------------------------------
         CALL LIBENT(ICOU)
         ICHOIX=1
         IF (ICOU.NE.0) THEN
            CALL ELNLIN(M,NFDATA,NDSD,NDIM,NNR,NBRE,NBREA,
     +                  N,ICHOIX)
            IF (NDSD+NNR .NE. 0)  FONEFF = .TRUE.
            IF (NBRE .NE. 0)      FONPRE = .TRUE.
            IF (NBREA .NE. 0)     FONDIR = .TRUE.
         END IF
C
C        PREPARATION
C        ============
         IF (MODE.EQ.3) THEN
             CALL LIBRDP(PENAL)
             CALL LIBRDP(RR)
             IMODE = 1
C
             NOMSD  = 'NOPO'
             NOMFIC = NOMFSD(NOMG,NOMSD)
             NINOPO = 1
             CALL TRUNIT(NFNOPO)
             CALL OUVRIR(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
C
             NOMSD  = 'MAIL'
             NOMFIC = NOMFSD(NOMG,NOMSD)
             NIMAIL = 1
             CALL TRUNIT(NFMAIL)
             CALL OUVRIR(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
C
             NOMSD  = 'COOR'
             NOMFIC = NOMFSD(NOMG,NOMSD)
             NICOOR = 1
             CALL TRUNIT(NFCOOR)
             CALL OUVRIR(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
C
             NITAE = 1
             CALL TRUNIT(NFTAE)
             CALL OUVRIR(NFTAE,' ','SCRATCH,UNFORMATTED',0,IOSTAT)
C
             IF (NTYPE.LT.3) THEN
C
C               TRIANGLE PLAN
C               -------------
                CALL PRELA3(M,NFNOPO,NINOPO,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                      NFBDCL,NIBDCL,NFAUX,IEAXI,GRAB7P,SECO7P,
     +                      NFTAE,NITAE,RR,PENAL,IMODE,NFMATR,NIMATR,
     +                      NFAMAT,NIAMAT,NFB,NIB,FONEFF,EFFORT)
             ELSE IF(NTYPE .EQ. 3 .OR. NTYPE .EQ. 5) THEN
C
C               TRIANGLE AXI
C               ------------
                CALL PRELA3(M,NFNOPO,NINOPO,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                      NFBDCL,NIBDCL,NFAUX,IEAXI,GRAB7,SECON7,
     +                      NFTAE,NITAE,RR,PENAL,IMODE,NFMATR,NIMATR,
     +                      NFAMAT,NIAMAT,NFB,NIB,FONEFF,EFFORT)
             ELSE IF(NTYPE .EQ. 4 .OR. NTYPE .EQ. 6) THEN
C
C               QUADRILATERE AXI
C               ----------------
                CALL PRELA3(M,NFNOPO,NINOPO,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                      NFBDCL,NIBDCL,NFAUX,IEAXI,GRAB4,SECON4,
     +                      NFTAE,NITAE,RR,PENAL,IMODE,NFMATR,NIMATR,
     +                      NFAMAT,NIAMAT,NFB,NIB,FONEFF,EFFORT)
             ELSE
C
C               3D
C               --
                CALL PRELA3(M,NFNOPO,NINOPO,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                      NFBDCL,NIBDCL,NFAUX,IEAXI,GRAB8,SECON8,
     +                      NFTAE,NITAE,RR,PENAL,IMODE,NFMATR,NIMATR,
     +                      NFAMAT,NIAMAT,NFB,NIB,FONEFF,EFFORT)
             END IF
             CLOSE(NFTAE)
             CLOSE(NFMAIL)
             CLOSE(NFCOOR)
             CLOSE(NFNOPO)
        END IF
C
C       ETAPE DE CALCUL
C       ===============
        ICODE = 1
        CALL LIBENT(ICONT)
        IMODE = 1
        IF (NTYPE.EQ.1) THEN
C
C          DEFORMATIONS PLANES
C          -------------------
           CALL GDEFIN(M,NFMATR,NIMATR,IMODE,ICODE,NFAMAT,
     +                 NIAMAT,NFB,NIB,NFAUX,NFREPR,NFBS,NIBS,ICONT,
     +                 NFBDCL,NIBDCL,DOGDN2,DERID1,IEAXI,FONPRE,PRESS,
     +                 FONDIR,DIRECT)
        ELSE IF(NTYPE.EQ.2) THEN
C
C          CONTAINTES PLANES
C          -----------------
           CALL GDEFIN(M,NFMATR,NIMATR,IMODE,ICODE,NFAMAT,
     +                 NIAMAT,NFB,NIB,NFAUX,NFREPR,NFBS,NIBS,ICONT,
     +                 NFBDCL,NIBDCL,DOGDNP,DERID1,IEAXI,FONPRE,PRESS,
     +                 FONDIR,DIRECT)
        ELSE
C
C          AXISYMETRIQUE ET 3D
C          --------------------
           CALL GDEFIN(M,NFMATR,NIMATR,IMODE,ICODE,NFAMAT,
     +                 NIAMAT,NFB,NIB,NFAUX,NFREPR,NFBS,NIBS,ICONT,
     +                 NFBDCL,NIBDCL,DOGDN3,DERID1,IEAXI,FONPRE,PRESS,
     +                 FONDIR,DIRECT)
        END IF
        CLOSE(NFMATR)
        CLOSE(NFAMAT)
        CLOSE(NFB)
        CLOSE(NFBS)
        CLOSE(NFAUX)
        CLOSE(NFREP)
        CLOSE(NFBDCL)
        CLOSE(NFDATA)
        CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:1) .EQ. 'END' ) THEN
        RETURN
      ELSE
        WRITE (IMPRIM,110)
      END IF
      GO TO 1
      END
