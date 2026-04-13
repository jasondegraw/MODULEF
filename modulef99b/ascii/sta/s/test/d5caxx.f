      PROGRAM D5CAXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCHMARK MODULEF NUMERO 5 :TEST D'ELASTICITE
C   -----------------      DEFORMATIONS-CONTRAINTES PLANES  ( 1986 )
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   S.D.E. : MAIL COOR  DE NON T5MAIL ET T5COOR
C
C   S.D.S. : TAE BDCL DE NOM T5TAE ET T5BDCL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 03  : CALCULS ELEMENTAIRES ET BLOCAGES DE LA FLECHE
C  ...................................................................
      PARAMETER ( LM = 45000)
      COMMON M(LM)
      DOUBLE PRECISION DM
      EQUIVALENCE (M(1),DM)
C
      DOUBLE PRECISION VAL,ERO,TENSEL,FOMEGA,FGAMA,EPSZER,SIGZER,
     +   VALCLD
      DIMENSION IOPT(4),NOFR(2,3),VAL(2)
     +          ,NONDSD(10),NOREFD(10),TENSEL(6,1),FOMEGA(1,2,1),
     +          FGAMA(1,2,1),ERO(10),EPSZER(10),SIGZER(10)
      DIMENSION L1(10),L2(10)
      CHARACTER*72 NOMMAI,NOMCOO,NOMTAE,NOMBDC
      LOGICAL FONINT
      COMPLEX VALCLC
      EXTERNAL VALCLR,VALCLD,VALCLC
C
C
      NNN   = 0
      IMPRE = 5
      CALL ESPION('D5CAXX')
      CALL INITIS(M,LM,IMPRE,NNN)
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
C
      NOMMAI = 'T5MAIL'
      NOMCOO = 'T5COOR'
      NOMTAE = 'T5TAE'
      NOMBDC = 'T5BDCL'
C
C APPEL DU MODULE ELASCT => S.D. TAE
C ----------------------
C CALCUL DE LA MATRICE DE RAIDEUR , DU SECOND MEMBRE , DES CONTRAINTES
C IL Y A DONC 3 TABLEAUX ASSOCIES A CHAQUE ELEMENT
C
      IOPT(1) = 0
      IOPT(2) = 1
      IOPT(3) = 1
      IOPT(4) = 1
      NNT   = ICHAR4('RIEN')
C
      CALL TRUNIT(NFMAIL)
      CALL OUVRIS(NFMAIL,NOMMAI,'OLD,UNFORMATTED',0)
      NIMAIL = 1
C
      CALL TRUNIT(NFCOOR)
      CALL OUVRIS(NFCOOR,NOMCOO,'OLD,UNFORMATTED',0)
      NICOOR = 1
C
      CALL TRUNIT(NFTAE)
      CALL OUVRIS(NFTAE,NOMTAE,'UNFORMATTED',0)
      NTTAE  = 0
      NITAE  = 1
      NFPOBA = 0
      NL     = 0
      NTHELA = 0
      NAXIS  = 0
      NOPTIO = 2
      NDSM   = 1
      NBNDSD = 1
      NONDSD(1) = 1
C
      NBREFD = 1
      NOREFD(1) = 3
C
      TENSEL(1,1) = 50000.D0
      TENSEL(2,1) = 0.25D0
      TENSEL(3,1) = 0.D0
      TENSEL(4,1) = 0.D0
      TENSEL(5,1) = 0.D0
      TENSEL(6,1) = 0.D0
C
      FOMEGA(1,1,1) = 0.D0
      FOMEGA(1,2,1) = 0.D0
C
      FGAMA(1,1,1) = 0.D0
      FGAMA(1,2,1) = -0.1D0
      CALL ELASCT(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NBNDSD,NONDSD,
     +            NBREFD,NOREFD,NAXIS,NOPTIO,ERO,TENSEL,
     +            FOMEGA,FGAMA,EPSZER,SIGZER,
     +            NDSM,NFTAE,NITAE,NTTAE,IOPT,NL,L1,L2,NNT,
     +            NFPOBA,NTHELA,NFBO,NIBO,NFNDL1,NINDL1)
C
C APPEL DU MODULE CONDL1 => S.D. NDL1 (FUNCTION LRNDL1 ET NDL)
C ----------------------
C NDL(I+1) = NUMERO DU DERNIER D.L DU NOEUD I
C
      CLOSE(NFMAIL)
      CLOSE(NFCOOR)
      NNPSEG = 10000
      NFMAIL = 0
      NFNDL1 = 0
      NINDL1 = 1
      CALL CONDL1(M,NNPSEG,NFMAIL,NIMAIL,NFNDL1,NINDL1,LNOET,NNOMAX,ND,
     +            NDLMAX)
C
C APPEL DU MODULE COBDC2  => S.D. BDCL
C ----------------------
      NBFR = 2
      DO 1 I=1,2
         NOFR(I,1) = 1
         NOFR(I,2) = I
         NOFR(I,3) = ICHAR4('VN  ')
         VAL(I)    = 0.
    1 CONTINUE
      NTY   = 5
      NNOP  = ICHAR4('NO16')
      IEMAIL = 1
      IETYNO = 0
      NFTYNO = 0
      NITYNO = 1
      IEMPLR = 0
      NFMPLR = 0
      NIMPLR = 1
      NOPFI  = 0
C
      CALL TRUNIT(NFBDCL)
      CALL OUVRIS(NFBDCL,NOMBDC,'UNFORMATTED',0)
      NIBDCL = 1
      CALL BAVARD(5)
      NTBDCL = 0
      IC     = 1
      NCLR  = 0 
      ITA5 = 0
      NMTRL = 0
      FONINT = .FALSE.
      CALL COBDC1(M,IC,NBFR,NOFR,NTY,VAL,NCLR,NMTRL,ITA5,ITA5,IEMAIL,
     +     NFMAIL,NIMAIL,IETYNO,NFTYNO,NITYNO,IEMPLR,NFMPLR,NIMPLR,
     +     NFNDL1,NINDL1,NFCOOR,NICOOR,NFBDCL,NIBDCL,NTBDCL,NOPFI,
     +     FONINT,VALCLR,VALCLD,VALCLC)
      CLOSE(NFTAE)
      CLOSE(NFBDCL)
C
  100 FORMAT(50('*')/' BENCHMARK MODULEF NUMERO 5 : TEST D''ELASTICITE', #F
     +  /50('*')//46('*')/' CALCUL ET CONDITIONS AUX LIMITES  '/         #F
     +    46('*'))                                                       #F
C
C 200 FORMAT(50('*')/' BENCHMARK MODULEF NUMBER 5 : TEST OF ELASTICITY', #GB
C    +  /50('*')//46('*')/' COMPUTATION AND BOUNDARY CONDITIONS  '       #GB
C    +  /46('*'))                                                        #GB
      END
