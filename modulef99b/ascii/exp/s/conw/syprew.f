      SUBROUTINE SYPREW(M)
C ...................................................................
C     RESOLUTION D'UN PROBLEME DE VALEURS PROPRES PAR SYNTHESE MODALE
C         ----  ETAPE DE PREPARATION -----
C     BUT : CONSTRUIRE LES OPERATEURS NECESSAIRES
C     ---
C -------------------------------------------------------------------
C     ENTREES : LES S.D NOPO DE NOM NOMG.NOPO.0001 NOMG.NOPO.0002 .....
C     -------   LA S.D. MILI DE NOM NOMG.MILI
C
C     SORTIES : POUR LE CALCUL DES MODES PROPRES A
C     -------   INTERFACE FIXE :
C               LES S.D MUA DE RAIDEUR ET DE MASSE ASSOCIEES A CHAQUE
C               SOUS DOMAINE
C               LES S.D BDCL ET NDL1 ASSOCIEES A CHAQUE SOUS DOMAINE
C               POUR LE CALCUL DES MODES DE COUPLAGE PAR DECOMPOSITION
C               DE DOMAINE :
C               LES S.D MUA ET S.D AMAT.
C
C               LE NOM DE CES STRUCTURES DE DONNEES EST CONTRUIT COMME
C               POUR NOPO
C
C     DONNEES : NOM GENERIQUE DES FICHIERS     -- NOM
C     -------   NOMBRE DE SOUS-DOMAINES        -- NDSD
C               UTILISATION DE POBA     OUI    -- 1
C                                       NON    -- 0
C               SI POBA EST UTILISE SON NOM    -- NMPOBA
C               DIMENSION DE L'ESPACE          -- NDIM
C               NOMBRE DE SURFACES COURBES     -- NBSC
C               SI NBSC NON NUL LISTE          -- NOSC(NBSC)
C               NOMBRE DE LIGNES COURBES       -- NBLC
C               SI NBLC NON NUL LISTE          -- NOLC(NBLC)
C               NOM DE LA BIBLIOTHEQUE         -- NOMBIB
C               NOMBRE DETYPES D'EL DROITS     -- NTYED
C               LISTE DES ELEMENTS DROITS
C               NOMBRE DETYPES D'EL COURBES    -- NTYEC
C               LISTE DES ELEMENTS COURBES
C   CONDITIONS AUX LIMITES DU PROBLEME
C               NOMBRE DE TRIPLETS C.L.        -- NBFR
C               TYPE DES VALEURS DE BLOCAGE    -- NTY
C               LISTE TRIPLETS                 -- REF INC.VARIATIONNELLE
C                                                 MNEMO
C               VALEURS DE BLOQUAGE            -- VAL
C   CONDITIONS AUX LIMITES SUR L'INTERFACE  POUR LA DECOMPOSITION
C   DE DOMAINE
C               NOMBRE DE TRIPLETS C.L.        -- NBFR
C               TYPE DES VALEURS DE BLOCAGE    -- NTY
C               LISTE TRIPLETS                 -- REF INC.VARIATIONNELLE
C                                                 MNEMO
C               PROVENANCE DU PB               -- NPROV
C               IOPT DE THELAS 0 1 SI MAT      -- IOPT
C               NBRE DE D.L PAR NOEUD          -- ND
C   CONDITIONS AUX LIMITES POUR L'INTERFACE FIXE
C               NOMBRE DE TRIPLETS C.L.        -- NBFR
C               TYPE DES VALEURS DE BLOCAGE    -- NTY
C               LISTE TRIPLETS                 -- REF INC.VARIATIONNELLE
C                                                 MNEMO
C               VALEURS DE BLOQUAGE            -- VAL
C -----------------------------------------------------------------
C PROGRAMMEUR : FREDERIC D HENNEZEL INRIA 1991
C .....................................................................
      PARAMETER (NBRESD = 16,LPAGE=256)
      CHARACTER*80 NOMFIC,NONOPO,NOMUA,NOMSD*4,NOMTAB*4
      CHARACTER*80 NOMUAK,NOMUAM,NOBDCL,NONDL1,NOAMAT
      CHARACTER NOMG*72,NOMFSD*80,NUMALP*1 ,CHAR4*4,NMPOBA*72
      DOUBLE PRECISION D1(1), D2(1)
      LOGICAL FONINT
      COMPLEX VALCLC
      EXTERNAL FFRONT,VALCLR,VALCLD,VALCLC
      DIMENSION NFCOOR(NBRESD),NFMUAK(NBRESD),NFMUAM(NBRESD),
     &          ICCOOR(NBRESD),ICMUAM(NBRESD),ICMUAK(NBRESD),
     &          ICBDCL(NBRESD),NFNOPO(NBRESD),NICOOR(NBRESD),
     &          ICMAIL(NBRESD),ICNDL1(NBRESD),NIMUAM(NBRESD),
     &          NFBDCL(NBRESD),NIDNCL(NBRESD),NFNDL1(NBRESD),
     &          ICDNCL(NBRESD),NIMUAK(NBRESD),NFDNCL(NBRESD),
     &          NFAMAT(NBRESD),NINDL1(NBRESD),NFMUA(NBRESD)
      DIMENSION NOSDC(1),NOLC(100),ICODEL(36*NBRESD),IOPT(4)
      DIMENSION NOSC(100),NZCOOR(16),NZMUA(19)
      DIMENSION I1(1),ISAUV(3,4)
      DIMENSION M(*)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES  ? ')            #F
C 140 FORMAT(' -- NAME OF THE DATA FILE ? ')                            #GB
      IMPRIM = IINFO('I')
  20  WRITE (IMPRIM,140)
      FONINT = .FALSE.
C
C     LECTURE SUR NFDATA DES DONNEES
C     --------------------------
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT (NFDATA)
      CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 20
      REWIND NFDATA
      CALL LECTEU(NFDATA)
      CALL LIBCAR(NOMG)
      CALL LIBENT(NDSD)
C
C *********   ASSIGNER LES FICHIERS  ***********
C
C
C      NFBDCE = 0    OPTIM
      NFMAIL = 0
C
      NOMSD  = 'TAE '
      NOMFIC = NOMFSD(NOMG,NOMSD)
      NITAE  = 1
      CALL TRUNIT (NFTAE)
      CALL OUVRIS(NFTAE,NOMFIC,'UNFORMATTED',0)
C     POBA ?  ------
      CALL LIBENT(NFPOBA)
      IF ( NFPOBA .NE. 0 ) THEN
          CALL LIBCAR(NMPOBA)
          CALL INIDIR(1,M)
          CALL TRUNIT (NFPOBA)
          CALL OUVRIS(NFPOBA,NMPOBA,'OLD,DIRECT',LPAGE*IINFO('RECL'))
          NFPOBA = -NFPOBA
      END IF
C
      NOMSD  = 'SAUV'
      NOMFIC = NOMFSD(NOMG,NOMSD)
      CALL TRUNIT (NFSAUV)
      CALL OUVRIS(NFSAUV,NOMFIC,'UNFORMATTED',0)
C
      NOMSD  = 'MILI'
      NOMFIC = NOMFSD(NOMG,NOMSD)
C      NIMILI = 1    OPTIM
      CALL TRUNIT (NFMILI)
      CALL OUVRIS(NFMILI,NOMFIC,'OLD,UNFORMATTED',0)
C
      NOMSD  = 'NOPO'
      NONOPO = NOMFSD(NOMG,NOMSD)
      JJNOPO = INDEX(NONOPO,' ')
C
      NOMSD  = 'MUA '
      NOMUA = NOMFSD(NOMG,NOMSD)
      JJMUA = INDEX(NOMUA,' ')
C
      NOMSD  = 'MUAM'
      NOMUAM = NOMFSD(NOMG,NOMSD)
      JJMUAM = INDEX(NOMUAM,' ')
C
      NOMSD  = 'MUAK'
      NOMUAK = NOMFSD(NOMG,NOMSD)
      JJMUAK = INDEX(NOMUAK,' ')
C
      NOMSD  = 'BDCL'
      NOBDCL = NOMFSD(NOMG,NOMSD)
      JJBDCL = INDEX(NOBDCL,' ')
C
      NOMSD  = 'AMAT'
      NOAMAT = NOMFSD(NOMG,NOMSD)
      JJAMAT = INDEX(NOAMAT,' ')
C
      NOMSD  = 'NDL1'
      NONDL1 = NOMFSD(NOMG,NOMSD)
C      JJNDL1 = INDEX(NONDL1,' ')   OPTIM
C
C
C
C ***** LES DONNEES *****
C
C     DONEES DE COMACO
C     ----------------
      CALL LIBENT(NDIM)
      CALL LIBENT(NBSC)
      IF (NBSC .NE. 0 ) THEN
         DO 112 J = 1,NBSC
            CALL LIBENT(NOSC(J))
 112     CONTINUE
      END IF
      CALL LIBENT(NBLC)
      IF (NBLC .NE. 0 ) THEN
         DO 113 J = 1,NBLC
            CALL LIBENT(NOLC(J))
 113     CONTINUE
      END IF
      CALL LIBHOL(NOMBIB)
      CALL LIBENT(NTYED)
      I = 1
      ICODEL(I) = NTYED
      I = I + 1
      DO 6 K=1,2*NTYED
         CALL LIBHOL(ICODEL(I))
         I = I + 1
    6 CONTINUE
      CALL LIBENT(NTYEC)
      ICODEL(I) = NTYEC
      I = I + 1
      IF ( NTYEC .NE. 0 ) THEN
         DO 7 K=1,2*NTYEC
              CALL LIBHOL(ICODEL(I))
              I = I + 1
    7    CONTINUE
      END IF
      IL = I - 1
      IF (NDSD .GT. 1) THEN
         DO 110 I = 2,NDSD
            CALL TRTATA(ICODEL(1),ICODEL(IL*(I-1)+1),IL)
 110     CONTINUE
      END IF
C
C     DONNEES DE COBDC1   :
C     -----------------
C      ICONST = 1   OPTIM
      CALL LIBENT(NBFR)
      CALL LIBENT(NTY)
      CALL TYPMOT(NTY,NBREMO)
C   TABLEAU NOFR( 3,NBFR )
      CALL READRE(1,':NOF',IANOFR,3*NBFR,M,NSORTI)
      DO 4 I=1,NBFR
         J1 = I
         J2 = NBFR + I
         J3 = 2 * NBFR + I
         CALL LIBENT( M(IANOFR+J1-1) )
         CALL LIBENT( M(IANOFR+J2-1) )
         CALL LIBHOL( M(IANOFR+J3-1) )
    4 CONTINUE
C     TABLEAU ':VAL' (VALEUR DE BLOCAGE)
      IAVAL = 0
      LONG  = NBFR * NBREMO
      CALL READRE(NTY,':VAL',IAVAL,LONG,M,NSORTI)
      CALL LECTUT(NTY,M(IAVAL),LONG)
C
C     DONNEE DES MNEMOS A BLOQUER SUR LA JONCTION
C
C      ICONST = 1    OPTIM
      CALL LIBENT(NBFRI)
      CALL LIBENT(NTY)
      CALL TYPMOT(NTY,NBREMO)
C   TABLEAU NOFR( 3,NBFRI )
      CALL READRE(1,':NFI',IANOFI,3*NBFRI,M,NSORTI)
      DO 31 I=1,NBFRI
         J1 = I
         J2 = NBFRI + I
         J3 = 2 * NBFRI + I
         CALL LIBENT( M(IANOFI+J1-1) )
         CALL LIBENT( M(IANOFI+J2-1) )
         CALL LIBHOL( M(IANOFI+J3-1) )
   31 CONTINUE
C     TABLEAU ':VAL' (VALEUR DE BLOCAGE)
      IAVAI = 0
      LONG  = NBFRI * NBREMO
      CALL READRE(NTY,':VAI',IAVAI,LONG,M,NSORTI)
      DO 30 I = 1,NBFRI
        M(IAVAI+I-1) = 0
   30 CONTINUE
C
C CONDITIONS AUX LIMITES AVEC INTERFACE BLOQUEE
C
C     DONNEES DE COBDC1   :
C     -----------------
      ICONST = 1
      CALL LIBENT(NBFRG)
      CALL LIBENT(NTY)
      CALL TYPMOT(NTY,NBREMO)
C   TABLEAU NOFR( 3,NBFRG )
      CALL READRE(1,':NOG',IANOFG,3*NBFRG,M,NSORTI)
      DO 44 I=1,NBFRG
         J1 = I
         J2 = NBFRG + I
         J3 = 2 * NBFRG + I
         CALL LIBENT( M(IANOFG+J1-1) )
         CALL LIBENT( M(IANOFG+J2-1) )
         CALL LIBHOL( M(IANOFG+J3-1) )
   44 CONTINUE
C     TABLEAU ':VAL' (VALEUR DE BLOCAGE)
      IAVAL = 0
      LONG  = NBFRG * NBREMO
      CALL READRE(NTY,':VAG',IAVAG,LONG,M,NSORTI)
      CALL LECTUT(NTY,M(IAVAG),LONG)
C
C     DONNEES DE THELAS
C     -----------------
C     NPROV ?  ------
      CALL LIBENT(NPROV)
C     IOPT ?  ------
      CALL LECTU4(1,IOPT(1),IOPT(2),IOPT(3),IOPT(4))
      NNTAE = ICHAR4('RIEN')
      CALL LIBENT(ND)
      NDSM = 1
      VTG   = 1.E+16
C   *******************************************************************
C   ******                                                       ******
C   ******      BOUCLE SUR LES SOUS - DOMAINES                   ******
C   ******                                                       ******
C   *******************************************************************
        DO 1 NDS = 1,NDSD
         WRITE(NONOPO(JJNOPO:JJNOPO+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFNOPO(NDS))
         CALL OUVRIS(NFNOPO(NDS),NONOPO,'OLD,UNFORMATTED',0)
C
         WRITE(NOBDCL(JJBDCL:JJBDCL+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFBDCL(NDS))
         CALL OUVRIS(NFBDCL(NDS),NOBDCL,'UNFORMATTED',0)
C
         WRITE(NOMUAK(JJMUAK:JJMUAK+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFMUAK(NDS))
         CALL OUVRIS(NFMUAK(NDS),NOMUAK,'UNFORMATTED',0)
         NIMUAK(NDS) = NDS
C
         WRITE(NOMUAM(JJMUAM:JJMUAM+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFMUAM(NDS) )
         CALL OUVRIS(NFMUAM(NDS),NOMUAM,'UNFORMATTED',0)
         NIMUAM(NDS) = NDS + NDSD
C
C ***    APPEL DE COMACO
C        ---------------
         NBSDC  = 0
         NPACD  = 100000
         NDCSMC = 100000
         NOPOEX = 1
         NTMAIL = 0
         NTCOOR = 0
         NOPFI  = 0
C
         IDTECA    = 0
         NFCOOR(NDS) = 0
         NDSDC  = NDSD
         CALL COMACO(M,NDIM,NDSDC,NBSDC,NOSDC,NNR,NBSC,NOSC,NBLC,NOLC,
     1               IDTECA,NOMBIB,ICODEL,NOPOEX,NFNOPO(NDS),NDS,NFMAIL,
     2               NDS,NTMAIL,NOPFI,NFCOOR(NDS),NDS,NTCOOR,NPACD,
     3               NDCSMC,FONINT,FFRONT)
C         CALL TUERSD(M,'NOPO',NDS,0)
C ***    APPEL DE COBDC1:CONDITIONS AUX LIMITES
C        -------------------------------------------
         NOMTAB = 'MA'//NUMALP(NDS)//'%'
         CALL TROUVE(NYP,NOMTAB,ICMAIL(NDS),LZMAIL,I,M)
         IAMAI2 = M(ICMAIL(NDS)+8)
         NCOPNP = M(IAMAI2+7)
         IF (NCOPNP .EQ. 0) THEN
            CALL CORNOE(M,NFMAIL,NDS,NFCOOR(NDS),NDS,NFCOOR(NDS)
     &                 ,NDSD+NDS,  NTCOOR)
            NICOOR(NDS) = NDSD+NDS
         ELSE
            NICOOR(NDS) = NDS
         END IF
C        ------  CONDL1       ------
         IF (ND .EQ. 0) THEN
         NNPSEG  = 10000
         CALL CONDL1(M,NNPSEG,NFMAIL,NDS,NFNDL1(NDS),NINDL1(NDS),LNOET,
     +                  NNOMAX,ND,NDLMAX)
         ENDIF
         IEMAIL = 1
         IETYNO = 0
         IEMPLR = 0
         NFBDCE = 0
         NTBDCL = 0
         NOPTFI = 0
         NCLRL  = 0
         CALL COBDC1(M,ICONST,NBFR,M(IANOFR),NTY,M(IAVAL),NCLRL,N,I1,
     &              I1,IEMAIL,NFMAIL,NDS,
     &              IETYNO,IETYNO,IETYNO,IEMPLR,IEMPLR,IEMPLR,
     &              NFNDL1(NDS),NDS,NFCOOR(NDS),NICOOR(NDS),NFBDCE,
     &              NDS,NTBDCL,NOPTFI,FONINT,VALCLR,VALCLD,VALCLC)
         NOMTAB = 'BD'//NUMALP(NDS)//'%'
         CALL TROUVE(NYP,NOMTAB,ICBDCL(NDS),LZBDCL,I,M)
         IABDC2 = M(ICBDCL(NDS)+8)
         NCART  = M(IABDC2+1)
C
C  CONDITIONS AUX LIMITES INTERNES
C
         NFDNCL(NDS) = 0
         NIDNCL(NDS) = NDS + NDSD
         CALL COBDC1(M,ICONST,NBFRI,M(IANOFI),NTY,M(IAVAI),NCLRL,N,I1,
     &              I1,IEMAIL,NFMAIL,NDS,
     &              IETYNO,IETYNO,IETYNO,IEMPLR,IEMPLR,IEMPLR,
     &              NFNDL1(NDS),NDS,NFCOOR(NDS),NICOOR(NDS),NFDNCL(NDS),
     &              NIDNCL(NDS),NTBDCL,NOPTFI,FONINT,VALCLR,VALCLD)
C
C   INITIALISTATION DE ICDNCL
C
         NOMTAB = 'BD'//NUMALP(NIDNCL(NDS))//'%'
         CALL TROUVE(NYP,NOMTAB,ICDNCL(NDS),LZBDCL,I,M)
C
C *** INITIALISATION DES TABLBEAUX DES NUMEROS DE DEGRES DE LIBERTES
C
         CALL SDREST(M,'COOR',NFCOOR(NDS),NICOOR(NDS),NZCOOR,16,N1,
     &               ICCOOR(NDS))
         NP            = M( M(ICCOOR(NDS)+8) +3 )
C  INITIALISER LA S.D.NDL1
         IY            = LRNDL1(1,M,ND,NP,NFNDL1(NDS)) 
         CALL READRE(1,'DGL'//NUMALP(NDS),ICNDL1(NDS),NP+1,M,N)
         DO 919 IJ = 1,NP+1
            M(ICNDL1(NDS)+IJ-1) = NDL(IJ)
 919     CONTINUE
C
C CONDITIONS AUX LIMITES POUR LES PROBLEMES LOCAUX
C
         IEMAIL = 1
         IETYNO = 0
         IEMPLR = 0
         NTBDCL = 0
         NOPTFI = 0
         NCLRL  = 0
         NIBDCL = 2*NDSD + 1
         CALL COBDC1(M,ICONST,NBFRG,M(IANOFG),NTY,M(IAVAG),NCLRL,N,I1,
     &              I1,IEMAIL,NFMAIL,NDS,
     &              IETYNO,IETYNO,IETYNO,IEMPLR,IEMPLR,IEMPLR,
     &              NFNDL1(NDS),NDS,NFCOOR(NDS),NICOOR(NDS),NFBDCL(NDS),
     &              NIBDCL,NTBDCL,NOPTFI,FONINT,VALCLR,VALCLD)
C
C ***    APPEL DE THELAS
C        ---------------
         NTHELA = 0
         NFB0   = 0
         NIB0   = 0
         IEMILI = 1
         IEFORC = 0
         NFFORC = 0
         NL     = 0
         CALL THELAS(M,M,M,NFMAIL,NDS,NFCOOR(NDS),NDS,
     &                 IEMILI,NFMILI,IEMILI,IEFORC,NFFORC,IEFORC,
     &                 NFTAE,NITAE,NTTAE,IOPT,NL,D1,D2,NNTAE,NPROV,
     &                 NFPOBA,NTHELA,NFB0,NIB0,NFNDL1(NDS),NINDL1(NDS))
         NOMTAB = 'TA'//NUMALP(NITAE)//'%'
         CALL TROUVE(NYP,NOMTAB,ICTAE,LZBDCL,I,M)
         IATAE2  = M(ICTAE+8)
         NOT1    = M(IATAE2 + 11)
         NOT2    = M(IATAE2 + 10)
C
C ***    APPEL DU MODULE PREPAC  = > S.D. MUAK INCOMPLETE
C        ----------------------
         NNOMAX = 0
         NCODST = 1
         NTMUA  = 0
         NFZERO = 0
         CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NDS,
     &               NFNDL1,NDS,NFBDCL(NDS),NDS,NFZERO,
     &               NIMUAK(NDS),NTMUA,LBDP,LBDPDL,LNDLMU,LLA,LLB)
         CALL INICSD(M,'MUA ',NIMUAK(NDS),NZMUA,19,NCMUA,ICMUAK(NDS))
C
C ***    APPEL DU MODULE ASSMUA  = > S.D. MUAK AVEC A MATRICE PROFIL
C        ----------------------
         CALL ASSMUA(M,NOT1,NFTAE,NITAE,NFNDL1,NDS,
     &               NFZERO,NIMUAK(NDS),NFMUAK(NDS),NIMUAK(NDS))
         NOMTAB = 'MU'//NUMALP(NDS)//'%'
         CALL TROUVE(NYP,NOMTAB,ICMUAK(NDS),LZMUA,I,M)
         M(M(ICMUAK(NDS)+2)+31) = 1
         LMUA5   = M(ICMUAK(NDS)+18)
         NOMTAB = 'MU'//NUMALP(NDS)//NUMALP(6)
         CALL READRE(NTY,NOMTAB,IAMUA6,LMUA5,M,N)
C
C        CREER LE TABLEAU MUA1
C        -------------------
         M(ICMUAK(NDS)+6)       = 22
         CALL READRE(1,CHAR4(M(ICMUAK(NDS)+4)),M(ICMUAK(NDS)+5),
     &               M(ICMUAK(NDS)+6),M,N)
         IAAS      = M(ICMUAK(NDS)+5)
         M(IAAS)   = ICHAR4(NOMTAB)
         M(IAAS+1) = IAMUA6
         M(IAAS+2) = LMUA5
         M(IAAS+3) = NTY
         CALL TRCHTA ('LE TABLEAU MUA6 CONTIENT LA MATRICE DE NEUMAN'//
     &               '  FACTORISEE',M(IAAS+4),18)
         CALL TUERSD(M,'TAE ',NITAE,1)
C
C ***    APPEL DU MODULE PREPAC  = > S.D. MUAM INCOMPLETE
C        ----------------------
         NNOMAX = 0
         NCODST = 1
         NTMUA  = 0
         CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFZERO,NDS,
     &               NFNDL1,NDS,NFBDCL(NDS),NDS,NFMUAM(NDS),
     &               NIMUAM(NDS),NTMUA,LBDP,LBDPDL,LNDLMU,LLA,LLB)
         CALL INICSD(M,'MUA ',NIMUAM(NDS),NZMUA,19,NCMUA,ICMUAM(NDS))
C
C ***    APPEL DU MODULE ASSMUA  = > S.D. MUAM AVEC A MATRICE PROFIL
C        ----------------------
         CALL ASSMUA(M,NOT2,NFTAE,NITAE,NFNDL1,NDS,
     &               NFZERO,NIMUAM(NDS),NFMUAM(NDS),NIMUAM(NDS))
C
         CLOSE(NFMUAM(NDS))
         CLOSE(NFMUAK(NDS))
         CLOSE(NFBDCL(NDS))
 1    CONTINUE
      CLOSE(NFDATA)
      CLOSE(NFMILI)
      CLOSE(NFTAE)
C
C *** CONSTRUCTION DE LA SD DESCRIPTIVE DES SOUS-DOMAINES
C     ---------------------------------------------------
      EPS    = 1.E-04
      NFSV = 0
      CALL RECMAI(M,EPS,NDSD,NFCOOR,NICOOR,ICCOOR,NFDNCL,NIDNCL,
     +           ICDNCL,ICNDL1,ISAUV,NFSV,ND)
      IANFRO = ISAUV(2,2)
      IAFRON = ISAUV(2,3)
      LFRON  = M(ISAUV(2,1)+2)
      IGLOB  = M(ISAUV(2,1)+1)
      CALL READRE(NTY,':GLO',IAGL,IGLOB*NBREMO,M,N)
C
C     METTRE A ZERO LE TAB GLOB
C
      DO 10 I = 1,IGLOB*NBREMO
         M(IAGL+I-1) = 0
  10  CONTINUE
      CALL READRE(NTY,'COEF',IACOEF,2*LFRON*NBREMO,M,N)
      DO 2 NDS = 1,NDSD
C
C ***    CONSTRUCTION DE COEFFI
C        ----------------------
         IAMUA4  = M(ICMUAK(NDS)+14)
         IAMUA5  = M(ICMUAK(NDS)+17)
         LMUA5   = M(ICMUAK(NDS)+18)
         NTDL    = M(ICMUAK(NDS)+15 ) - 1
         NOEFI   = M(IANFRO+NDS)-M(IANFRO+NDS-1)
         CALL CALCOE(NTY,M(IAMUA4),NTDL,M(IAMUA5),M(IAMUA5),LMUA5/NBREMO
     &               ,M(IAGL),M(IAGL),IGLOB,
     &                M(IACOEF+NBREMO*M(IANFRO+NDS-1)),
     &                M(IACOEF+NBREMO*M(IANFRO+NDS-1)),
     &               NOEFI,M(IAFRON+2*M(IANFRO+NDS-1)) )
  2   CONTINUE
      CALL CALFIN(NTY,M(IAGL),M(IAGL),IGLOB,M(IACOEF),M(IACOEF),LFRON,
     &               M(IAFRON),M(IANFRO),NDSD )
      M(ISAUV(2,1)+3) = NTY
      ISAUV(1,4) = NTY
      ISAUV(2,4) = IACOEF
      ISAUV(3,4) = LFRON*NBREMO
C   *******************************************************************
C   ******                                                       ******
C   ******      BOUCLE SUR LES SOUS - DOMAINES                   ******
C   ******                                                       ******
C   *******************************************************************
C
      DO 3 NDS = 1,NDSD
C
C ***    CONSTRUCTION DE LA MATRICE NI*NOEFI
C        -----------------------------------
         WRITE(NOAMAT(JJAMAT:JJAMAT+4),'(A,I4.4)') '.',NDS
         NFMUAE = 0
         CALL TRUNIT (NFAMAT(NDS))
         CALL OUVRIS(NFAMAT(NDS),NOAMAT,'UNFORMATTED',0)
C
         NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
         CALL DMUAM(M,NFAMAT(NDS),NFMUAE,NDS,M(IAFRON+2*M(IANFRO+NDS-1))
     &              ,NOEFI)
         CLOSE(NFAMAT(NDS))
C
         IAMUA4  = M(ICMUAK(NDS)+14)
         IAMUA5  = M(ICMUAK(NDS)+17)
         IAMUA6  = M(M(ICMUAK(NDS)+5)+1)
         LMUA5   = M(ICMUAK(NDS)+18)
C
C         IABDC2  = M(ICBDCL(NDS)+8)   OPTIMI
         IABDC3  = M(ICBDCL(NDS)+11)
         IABDC4  = M(ICBDCL(NDS)+14)
C
C
C  (FRONTIERE EXTERNE)
C
         IF (NCART .NE. 0) THEN
         CALL CLIMJT(NTY,NCART,M(IABDC3),M(IABDC4),M(IABDC4),NTDL,
     &               M(ICNDL1(NDS)),M(IAMUA4),
     &               LMUA5/NBREMO,M(IAMUA5),M(IAMUA5),VTG,ND)
         ENDIF
C
C ***    FACTORISATION DE CHOLESKY  DE LA MATRICE NEUMAN
C        --------------------------------------------------
         NENTRE  = 0
         IF (NTY .EQ. 5) THEN
            EPS     = 1.E-06
            CALL CROC1D(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,IMPRE,
     &                  M(IAMUA6),NRETOU)
         ELSE
            EPS     = 1.E-3
            CALL CROC1R(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,IMPRE,
     &                  M(IAMUA6),NRETOU)
         END IF
C
C ***    PRISE EN COMPTE DES C.L POUR LA MATRICE
C        -----------------------------------------
C                (FRONTIERE INTERNE)
         CALL CLIMII(NTY,NOEFI, M(IAFRON+2*M(IANFRO+NDS-1)),NTDL,
     &               M(IAMUA4),LMUA5/NBREMO,M(IAMUA5),M(IAMUA5),VTG)
C
C ***    FACTORISATION DE CHOLESKY  DE LA MATRICE DIRICHLET
C        --------------------------------------------------
         IF (NTY .EQ. 5) THEN
            CALL CHMC1D(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,IMPRE,
     &                  M(IAMUA5),NRETOU)
         ELSE
            EPS = 1.E-6
            CALL CHMC1R(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,IMPRE,
     &                  M(IAMUA5),NRETOU)
         END IF
C
C ***    SAUVEGARDE DES SDS MUA ET B
C        ---------------------------
C
         WRITE(NOMUA(JJMUA:JJMUA+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFMUA(NDS) )
         CALL OUVRIS(NFMUA (NDS),NOMUA,'UNFORMATTED',0)
C
         CALL SDSAUV(M,'MUA ',NFMUA(NDS),NDS,M(ICMUAK(NDS)),18,NCMUA,
     &                ICMUAK(NDS),IPT)
         IF (NFMUA(NDS).GT.0)
     &       WRITE(NFMUA(NDS)) LMUA5,(M(IAMUA5+I-1),I=1,LMUA5)
          CLOSE(NFMUA(NDS))
  3     CONTINUE
C   *******************************************************************
C   ************  FIN DE LA BOUCLE SUR LES SD *************************
C   *******************************************************************
      IELECT     = 2
      CALL LECFIC(M,NFSAUV, ISAUV,IELECT)
      STOP
      END
