      SUBROUTINE PRSDOW(M)
C     ...............................................................
C     RESOLUTION D'UN PROBLEME ELLIPTIQUE PAR DECOMPOSITION DE DOMAINES
C         ----  ETAPE DE PREPARATION -----
C     BUT : CONSTRUIRE LES OPERATEURS NECESSAIRES
C     ---
C -----------------------------------------------------------------
C     ENTREES : LES S.D NOPO DE NOM NOM.NOPO.0001 NOM.NOPO.0002 .....
C     -------   LA S.D. MILI DE NOM NOM.MILI
C               LA S.D. FORC DE NOM NOM.FORC
C     SORTIES : LES S.D MUA,AMAT,B NOM CONSTRUIT COMME POUR NOPO
C     -------   LE FICHIER AUXILIAIRE NOM.SAUV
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
C               NOMBRE DE TRIPLETS C.L.        -- NBFR
C               LISTE DES REFERENCES
C               LISTE DES D.D A BLOQUER
C               TYPE DES VARIABLES             -- NTY
C               PROVENANCE DU PB               -- NPROV
C               IOPT DE THELAS 0 1 SI MAT      -- IOPT
C               NBRE DE D.L PAR NOEUD          -- ND
C -----------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      PARAMETER (NBRESD = 222,LPAGE=256)
      CHARACTER*80 NOMFIC,NONOPO,NOMUA,NOAMAT,NOB,NOMSD*4,NOMTAB*4
      CHARACTER NOMG*72,NOMFSD*80,NUMALP*1 ,CHAR4*4,NMPOBA*72
      LOGICAL FONINT
      COMPLEX VALCLC
      EXTERNAL FFRONT,VALCLR,VALCLD,VALCLC
      DOUBLE PRECISION D1(1),D2(1)
      REAL VAL(1)
      DIMENSION NFCOOR(NBRESD),NFMUA(NBRESD),NFB(NBRESD),NFAMAT(NBRESD),
     &          ICCOOR(NBRESD),ICMUA(NBRESD),ICB(NBRESD),ICMAIL(NBRESD),
     &          ICBDCL(NBRESD),NFNOPO(NBRESD),NICOOR(NBRESD),NZNOPO(19)
      DIMENSION NOSDC(1),NOLC(500),NOSC(500),ICODEL(36*NBRESD),IOPT(4)
      DIMENSION M(*)
      DIMENSION  NOFR(100),I1(1),ISAUV(3,4)
CG
      DOUBLE PRECISION T1,T2,T3,T4,T5,T6,DINFO
CG
C
C__________THERMIQUE
      EXTERNAL TNMASS,TNRAID,TNSECM,TNCNTR
C__________ELASTICITE (TOUS LES ELEMENTS)
      EXTERNAL ENMASS,ENRAID,ENSECM,ENCNTR
C__________CALCUL DES DONNEES PHYSIQUES DU PROBLEME
      EXTERNAL FORCEV,MILIEV
C
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES  ? ')
  130 FORMAT(' %% ERREUR %% VOUS NE FAITES NI DE L ELASTICITE NI DE',
     &       ' LA THERMIQUE  ? ')
C
CG
      PRINT *, 'DEBUT DE PRSDOW'
      T1 = DINFO('CPU')
CG
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      IMPR1 = IMPRE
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
      NFMAIL = 0
C      NFBDCE = 0
C
       NITAE  = 1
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
      NOMSD  = 'MILI'
      NOMFIC = NOMFSD(NOMG,NOMSD)
C      NIMILI = 1
      CALL TRUNIT (NFMILI)
      CALL OUVRIS(NFMILI,NOMFIC,'OLD,UNFORMATTED',0)
C
      NOMSD  = 'FORC'
      NOMFIC = NOMFSD(NOMG,NOMSD)
C      NIFORC = 1
      CALL TRUNIT (NFFORC)
      CALL OUVRIS(NFFORC,NOMFIC,'OLD,UNFORMATTED',0)
C
      NOMSD  = 'SAUV'
      NOMFIC = NOMFSD(NOMG,NOMSD)
      CALL TRUNIT (NFSAUV)
      CALL OUVRIS(NFSAUV,NOMFIC,'UNFORMATTED',0)
C
      NOMSD  = 'NOPO'
      NONOPO = NOMFSD(NOMG,NOMSD)
      JJNOPO = INDEX(NONOPO,' ')
C
      NOMSD  = 'MUA '
      NOMUA = NOMFSD(NOMG,NOMSD)
      JJMUA = INDEX(NOMUA,' ')
C
      NOMSD  = 'AMAT'
      NOAMAT = NOMFSD(NOMG,NOMSD)
      JJAMAT = INDEX(NOAMAT,' ')
C
      NOMSD  = 'B   '
      NOB = NOMFSD(NOMG,NOMSD)
      JJB = INDEX(NOB,' ')
C
      DO 11 NDS = 1,NDSD
         WRITE(NONOPO(JJNOPO:JJNOPO+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFNOPO(NDS))
         CALL OUVRIS(NFNOPO(NDS),NONOPO,'OLD,UNFORMATTED',0)
         CALL SDREST(M,'NOPO',NFNOPO(NDS),NDS,NZNOPO,19,N1,ICNOPO)
         CLOSE(NFNOPO(NDS))
         NFNOPO(NDS) = 0
C
  11  CONTINUE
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
C     DONNEES DE COBDC1
C     -----------------
      CALL LIBENT(NBFR)
      CALL LECTUT(1,NOFR,NBFR*2)
      DO 30 I = 1,NBFR
C           NOFR(2*NBFR+I) = ICHAR4('VN  ')
         CALL LIBHOL(NOFR(2*NBFR+I))
   30 CONTINUE
      CALL LIBENT(NTY)
C
C     DONNEES DE THELAS
C     -----------------
C     NPROV ?  ------
      CALL LIBENT(NPROV)
C     IOPT ?  ------
      CALL LECTU4(1,IOPT(1),IOPT(2),IOPT(3),IOPT(4))
      NNTAE = ICHAR4('RIEN')
      CALL LIBENT(ND)
      NDSM  = 1
      VTG   = 1.E+20
      CALL TYPMOT(NTY,NBREMO)
C   *******************************************************************
C   ******                                                       ******
C   ******      BOUCLE SUR LES SOUS - DOMAINES                   ******
C   ******                                                       ******
C   *******************************************************************
C
CG
      T2 = DINFO('CPU')
      PRINT *, 'L''INITIALISATION A PRIS    ',  T2 - T1, 'SECONDES '
CG
      DO 1 NDS = 1,NDSD
          IF (NDS .GT. 1) CALL BAVARD(0)
CC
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
         CALL TUERSD(M,'NOPO',NDS,0)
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
            NICOOR(NDS) =NDS
         END IF
         ICONST = 2
         IEMAIL = 1
         IETYNO = 0
         IEMPLR = 0
         NFNDL1 = 0
         NINDL1 = 0
         NFBDCL = 0
         NTBDCL = 0
         NOPTFI = 0
         NCLRL  = 0
         CALL COBDC1(M,ICONST,NBFR,NOFR,NTY,VAL,NCLRL,N,I1,I1,
     &               IEMAIL,NFMAIL,NDS,
     &               IETYNO,IETYNO,IETYNO,IEMPLR,IEMPLR,IEMPLR,NFNDL1,
     &               NINDL1,NFCOOR(NDS),NICOOR(NDS),NFBDCL,NDS,
     &               NTBDCL,NOPTFI,FONINT,VALCLR,VALCLD,VALCLC)
         NOMTAB = 'BD'//NUMALP(NDS)//'%'
         CALL TROUVE(NYP,NOMTAB,ICBDCL(NDS),LZBDCL,I,M)
         IABDC2 = M(ICBDCL(NDS)+8)
         NCART  = M(IABDC2+1)
C
C ***    APPEL DU MODULE PREPAC  = > S.D. MUA INCOMPLETE
C        ----------------------
         NNOMAX = 0
         NCODST = 1
         NFMUAE = 0
         NTMUA  = 0
         CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NDS,
     &               NFNDL1,NINDL1,NFBDCL,NDS,NFMUAE,NDS,NTMUA,LBDP,
     &               LBDPDL,LNDLMU,LLA,LLB)

C
C ***    APPEL DE THEASS
C        ---------------
         NTHELA = 0
         NTTAE  = 0
         NFB0   = 0
         NIB0   = 0
         IEMILI = 1
         IEFORC = 1
         NL     = 0
         LVECT  = 1
C        TABLEAU DES COULEURS
C        NOM TAB COUL 00(NU DU SD) ET  NOMTAB = 'COU'//NUMALP(NDS)
         WRITE(NOMTAB(1:4),'(I4.4)') NDS
         NCODSB  = -1
         NFBE    = 0
         NTB     = 0
         IF ( NPROV .EQ. 1 ) THEN
            CALL THEASS(M,NFMAIL ,NDS,NFCOOR(NDS),NDS,IEMILI,
     +                  NFMILI,IEMILI,IEFORC,NFFORC,IEFORC,NITAE,
     +                  NTTAE,IOPT,NL,D1,D2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NIB0,NFNDL1,NINDL1,LVECT,NOMTAB,
     +                  TNMASS,TNRAID,TNSECM,TNCNTR,FORCEV,MILIEU,
     +                  NFNDL1,NINDL1,NFMUAE,NDS,NFMUAE,NDS,
     +                  NFBE,NDS,NTB)
         ELSE IF ( NPROV .EQ. 2 ) THEN
            CALL THEASS(M,NFMAIL ,NDS,NFCOOR(NDS),NDS,IEMILI,
     +                  NFMILI,IEMILI,IEFORC,NFFORC,IEFORC,NITAE,
     +                  NTTAE,IOPT,NL,D1,D2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NIB0,NFNDL1,NINDL1,LVECT,NOMTAB,
     +                  ENMASS,ENRAID,ENSECM,ENCNTR,FORCEV,MILIEU,
     +                  NFNDL1,NINDL1,NFMUAE,NDS,NFMUAE,NDS,
     +                  NFBE,NDS,NTB)
         ELSE
             WRITE(IMPRIM,130)
             CALL ARRET (2) 
         ENDIF
         CALL TUERSD(M,'MAIL',NDS,1)
C
         NOMTAB = 'MU'//NUMALP(NDS)//'%'
         CALL TROUVE(NYP,NOMTAB,ICMUA(NDS),LZMUA,I,M)
         M(M(ICMUA(NDS)+2)+31) = 1
         LMUA5   = M(ICMUA(NDS)+18)
         NOMTAB = 'MU'//NUMALP(NDS)//NUMALP(6)
         CALL READRE(NTY,NOMTAB,IAMUA6,LMUA5,M,N)
C
C        CREER LE TABLEAU MUA1
C        -------------------
         M(ICMUA(NDS)+6)       = 22
         CALL READRE(1,CHAR4(M(ICMUA(NDS)+4)),M(ICMUA(NDS)+5),
     &               M(ICMUA(NDS)+6),M,N)
         IAAS      = M(ICMUA(NDS)+5)
         M(IAAS)   = ICHAR4(NOMTAB)
         M(IAAS+1) = IAMUA6
         M(IAAS+2) = LMUA5
         M(IAAS+3) = NTY
         CALL TRCHTA ('LE TABLEAU MUA6 CONTIENT LA MATRICE DE NEUMAN'//
     &               '  FACTORISEE',M(IAAS+4),18)
C
         NOMTAB = 'B '//NUMALP(NDS)//'%'
         CALL TROUVE(NYP,NOMTAB,ICB(NDS),LZB,I,M)
         CALL READRE(1,'JLO'//NUMALP(NDS),IALOG,NCART,M,N)
         CALL READRE(NTY,'DID'//NUMALP(NDS),IADIDI,NCART*NBREMO,M,N)
C
C        CREER LE TABLEAU B1 ==> JLOG SERA ASSOCIE A LA SD B
C                            ==> DIDI SERA ASSOCIE A LA SD B
C        ----------------------------------------------------
         M(M(ICB(NDS)+2)+31) = 2
         M(ICB(NDS)+6)       = 44
         CALL READRE(1,CHAR4(M(ICB(NDS)+4)),M(ICB(NDS)+5),
     &               M(ICB(NDS)+6),M,N)
         IAAS      = M(ICB(NDS)+5)
         M(IAAS)   = ICHAR4('JLO'//NUMALP(NDS))
         M(IAAS+1) = IALOG
         M(IAAS+2) = NCART
         M(IAAS+3) = 1
         CALL TRCHTA ('LE TABLEAU JLOG CONTIENT LE POINTEUR SUR LES'//
     &   ' DEGRES DE LIBERTES  BLOQUES',M(IAAS+4),18)
         IAAS      = IAAS+22
         M(IAAS)   = ICHAR4('DID'//NUMALP(NDS))
         M(IAAS+1) = IADIDI
         M(IAAS+2) = NCART*NBREMO
         M(IAAS+3) = NTY
         CALL TRCHTA ('LE TABLEAU DIDI CONTIENT LE COEFF'//
     &   ' DIAGONAL * VTG  BLOQUES',M(IAAS+4),18)
         CALL TUERSD(M,'TAE ',NITAE,1)
 1    CONTINUE
C   *******************************************************************
C   ************  FIN DE LA BOUCLE SUR LES SD *************************
C   *******************************************************************
C
C *** CONSTRUCTION DE LA SD DESCRIPTIVE DES SOUS-DOMAINES
C     ---------------------------------------------------
CG
      T3 = DINFO('CPU')
      PRINT *, 'LA 1ERE BOUCLE SD A PRIS    ',  T3 - T2, 'SECONDES '
CG
      EPS    = 1.E-04
      NFSV = 0
      CALL RECOSD(M,EPS,NDSD,NFCOOR,NICOOR,ICCOOR,ISAUV,NFSV,ND)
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
         IAMUA4  = M(ICMUA(NDS)+14)
         IAMUA5  = M(ICMUA(NDS)+17)
         LMUA5   = M(ICMUA(NDS)+18)
         NTDL    = M(ICMUA(NDS)+15 ) - 1
         NOEFI   = M(IANFRO+NDS)-M(IANFRO+NDS-1)
         CALL CALCOE(NTY,M(IAMUA4),NTDL,M(IAMUA5),M(IAMUA5),LMUA5/NBREMO
     &              ,M(IAGL),M(IAGL),IGLOB,M(IACOEF+2*NBREMO*
     &              M(IANFRO+NDS-1)),M(IACOEF+2*NBREMO*M(IANFRO+NDS-1)),
     &              NOEFI,M(IAFRON+2*M(IANFRO+NDS-1)) )
  2   CONTINUE
      CALL CALFIN(NTY,M(IAGL),M(IAGL),IGLOB,M(IACOEF),M(IACOEF),LFRON,
     &               M(IAFRON),M(IANFRO),NDSD,VTG )
      M(ISAUV(2,1)+3) = NTY
      ISAUV(1,4) = NTY
      ISAUV(2,4) = IACOEF
      ISAUV(3,4) = LFRON*NBREMO*2
CG
      T4 = DINFO('CPU')
      PRINT *, 'LE CALCUL INTERFACE A PRIS    ',  T4 - T3, 'SECONDES ' 
CG    
C   *******************************************************************
C   ******                                                       ******
C   ******      BOUCLE SUR LES SOUS - DOMAINES                   ******
C   ******                                                       ******
C   *******************************************************************
C
C,,,,,,,C*KSR* ASSERT IGNORE CALLS
C,,,,,,*KSR* PTILE(NDS,NDS:1,NDSD, NUMTHREADS = NDSD, TILESIZE=(NDS:1))
      DO 3 NDS = 1,NDSD
C
C ***    CONSTRUCTION DE LA MATRICE NI*NOEFI
C        -----------------------------------
         NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
         NFAMAT(NDS) = 0
         CALL DMUAM(M,NFAMAT(NDS),NFMUAE,NDS,M(IAFRON+2*M(IANFRO+NDS-1))
     &              ,NOEFI)
C
         IAMUA4  = M(ICMUA(NDS)+14)
         IAMUA5  = M(ICMUA(NDS)+17)
         IAMUA6  = M(M(ICMUA(NDS)+5)+1)
         LMUA5   = M(ICMUA(NDS)+18)
C
         IAB4    = M(ICB(NDS)+14)
         LB4     = M(ICB(NDS)+15)
         IAB2    = M(ICB(NDS)+8)
         NTDL    = M(IAB2+9)
C
C ***    PRISE EN COMPTE DES CONDITIONS AUX LIMITES
C        -------------------------------------------
C
C                   CONSTRUCTION DE JLOG ET DE DIDI
C                  --------------------------------
C        LE TABLEAU JLOG EST ASSOCIE A LA SD B
C
         IABDC2  = M(ICBDCL(NDS)+8)
         IABDC3  = M(ICBDCL(NDS)+11)
         IABDC4  = M(ICBDCL(NDS)+14)
         IALOG   = M(M(ICB(NDS)+5)+1)
         IADIDI  = M(M(ICB(NDS)+5)+23)
C
C        CONTRIBUTION DE LA FRONTIERE EXTERNE
C        -------------------------------------
         NCART  = M(IABDC2+1)
C
C        CONTRIBUTION DE LA FRONTIERE INTERNE
C        -------------------------------------
C
C ***    PRISE EN COMPTE DES CL SUR LA MATRICE ET LE SECOND MEMBRE
C        ---------------------------------------------------------
C                (FRONTIERE EXTERNE)
         CALL CLIMIT(NTY,NCART,M(IABDC3),M(IABDC4),M(IABDC4),M(IALOG),
     &               M(IADIDI),M(IADIDI),NTDL,
     &               M(IAB4),M(IAB4),M(IAMUA4),LMUA5/NBREMO,M(IAMUA5),
     &               M(IAMUA5),VTG,ND)
C
C ***    FACTORISATION DE CHOLESKY  DE LA MATRICE NEUMAN
C        --------------------------------------------------
         NENTRE  = 0
         IF (NTY .EQ. 5) THEN
            EPS     = 1.E-12
            CALL CROC1D(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,IMPRE,
     &                  M(IAMUA6),NRETOU)
         ELSE
            NTYP = IINFO('REEL2')
            IF (NTYP .EQ. 2) THEN
               EPS     = 1.E-8
            ELSE
               EPS     = 1.E-6
            END IF
            CALL CROC1R(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,IMPRE,
     &                  M(IAMUA6),NRETOU)
         END IF
C         IF (IMPRE .NE. 0) WRITE(IMPRIM,*) 'FIN DU PB DE NEUMAN'
C
C ***    PRISE EN COMPTE DES C.L POUR LA MATRICE
C        -----------------------------------------
C                (FRONTIERE INTERNE)
         CALL CLIMII(NTY,NOEFI, M(IAFRON+2*M(IANFRO+NDS-1)),NTDL,
     &               M(IAMUA4),LMUA5/NBREMO,M(IAMUA5),M(IAMUA5),
     &               VTG,NCART,M(IALOG))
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
  3     CONTINUE
C   *******************************************************************
C   ************  FIN DE LA BOUCLE SUR LES SD *************************
C   *******************************************************************
CG
      T5 = DINFO('CPU')
      PRINT *, 'LA 2EME BOUCLE SD A PRIS    ',  T5 - T4, 'SECONDES '
CG
      IELECT     = 2
      CALL LECFIC(M,NFSAUV, ISAUV,IELECT)
      DO 90 NDS = 1,NDSD
C
C ***    SAUVEGARDE DES SDS MUA ET B ET AMAT
C        ------------------------------------ 
C        ===== MUA
C     
         WRITE(NOMUA(JJMUA:JJMUA+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFMUA(NDS) )
         CALL OUVRIS(NFMUA (NDS),NOMUA,'UNFORMATTED',0)
C
         CALL SDSAUV(M,'MUA ',NFMUA(NDS),NDS,M(ICMUA(NDS)),18,NCMUA,
     &                ICMUA(NDS),IPT)
         IAMUA5  = M(ICMUA(NDS)+17)
         LMUA5   = M(ICMUA(NDS)+18)
          IF (NFMUA(NDS).GT.0)
     &       WRITE(NFMUA(NDS)) LMUA5,(M(IAMUA5+I-1),I=1,LMUA5)
         CLOSE(NFMUA(NDS)) 
C
C        ===== B
C 
         WRITE(NOB(JJB:JJB+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFB(NDS))
         CALL OUVRIS(NFB(NDS),NOB,'UNFORMATTED',0)
         CALL SDSAUV(M,'B   ',NFB(NDS),NDS,M(ICB(NDS)),16,NCB,
     &                ICB(NDS),IPT)
         IAB4    = M(ICB(NDS)+14)
         LB4     = M(ICB(NDS)+15)
         IF (NFB(NDS).GT.0)
     &       WRITE(NFB(NDS)) LB4,(M(IAB4+I-1),I=1,LB4)
         CLOSE(NFB(NDS))
C
C        ===== AMAT
C 
         WRITE(NOAMAT(JJAMAT:JJAMAT+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFAMAT(NDS))
         CALL OUVRIS(NFAMAT(NDS),NOAMAT,'UNFORMATTED',0)
         NOMTAB = 'AM'//NUMALP(NDS)//'%'
         CALL TROUVE(NYP,NOMTAB,ICAMAT,LZAMAT,I,M)
         CALL SDSAUV(M,'AMAT',NFAMAT(NDS),NDS,M(ICAMAT),22,NCAMAT,
     &                ICAM,IPT) 
         IAAMA6 = M(ICAMAT+20)
         LAMA6  = M(ICAMAT+21)
         IF (NFAMAT(NDS).GT.0)
     &       WRITE(NFAMAT(NDS)) LAMA6,(M(IAAMA6+I-1),I=1,LAMA6)
C
         CLOSE(NFAMAT(NDS))
 90   CONTINUE
      CLOSE(NFDATA)
      CLOSE(NFMILI)
      CLOSE(NFFORC)
CG
       T6 = DINFO('CPU') 
       PRINT *, 'LES SAUVEGARDES ONT PRIS    ', T6 - T5, 'SECONDES '
       PRINT *, 'FIN DU PROGRAMME   '
CG
      STOP
      END
