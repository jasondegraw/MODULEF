      PROGRAM D4CAXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCHMARK MODULEF NUMERO 4 : TEST DE THERMIQUE STATIONNAIRE ( 1986)
C   -----------------     ELEMENT P3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   NFPOBA : FICHIER D'ACCES DIRECT DES POLYNOMES DE BASE
C            DE NOM  POBA
C   S.D.E. : MAIL COOR  DE NOM RESPECTIF T4MAIL ET T4COOR
C
C   S.D.S. : TAE BDCL DE NOM RESPECTIF T4TAE ET T4BDCL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 03  : CALCULS ELEMENTAIRES ET BLOCAGES P3
C  ...................................................................
C
      PARAMETER ( LPAGE = 256 ,LM = 45000)
      COMMON M(LM)
      DOUBLE PRECISION DM,VALCLD
      EQUIVALENCE (M(1),DM)
C
      CHARACTER*80 NOMPOB,NOMMAI,NOMCOO,NOMTAE,NOMBDC,KINFO
      DIMENSION IOPT(4),NOFR(3,3),VAL(3),NONDSD(10),NOREFD(10),
     +          CONDUC(3,1),FOMEGA(1,10),GTRANS(10),FGAMMA(1,10)
      LOGICAL FONINT
      COMPLEX VALCLC
      EXTERNAL VALCLR,VALCLD,VALCLC
C
      CALL ESPION('D4CAXX')
      NOMPOB = KINFO('POBA')
      NOMMAI = 'T4MAIL'
      NOMCOO = 'T4COOR'
      NOMTAE = 'T4TAE'
      NOMBDC = 'T4BDCL'
C
      NNN   = 0
      IMPRE = 5
      CALL INITIS(M,LM,IMPRE,NNN)
C
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)

C
C APPEL DU MODULE THERCT => S.D. TAE
C ----------------------
C CALCUL DE LA MATRICE DE RAIDEUR ET DU SECOND MEMBRE
C IL Y A DONC 2 TABLEAUX ASSOCIES A CHAQUE ELEMENT
C
      IOPT(1) = 0
      IOPT(2) = 1
      IOPT(3) = 1
      IOPT(4) = 0
      NNT    = ICHAR4('RIEN')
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
C
      CALL TRUNIT(NFPOBA)
      CALL OUVRIS(NFPOBA,NOMPOB,'OLD,DIRECT,UNFORMATTED',
     +            LPAGE*IINFO('RECL'))
      NFPOBA = - NFPOBA
      CALL INIDIR(1,M)
      NL     = 0
      NTHELA = 0
      NAXIS  = 0
      NOPTIO = 1
      NDSM   = 1
      NBNDSD = 1
      NONDSD(1) = 1
C
      NBREFD = 1
      NOREFD(1) = 1
C
      CONDUC(1,1) = 1.
      CONDUC(2,1) = 0.
      CONDUC(3,1) = 1.
C
      FOMEGA(1,1) = -4.
C
      GTRANS(1) = 3.
C
      FGAMMA(1,1) = -0.32
      CALL THERCT(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NBNDSD,NONDSD,
     +            NBREFD,NOREFD,NAXIS,NOPTIO,RO,CONDUC,
     +            FOMEGA,GTRANS,FGAMMA,THEPSI,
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
      NFNDL1 = 0
      NFMAIL = 0
      NFCOOR = 0
      NINDL1 = 1
      CALL CONDL1(M,NNPSEG,NFMAIL,NIMAIL,NFNDL1,NINDL1,LNOET,NNOMAX,ND,
     +            NDLMAX)
C
C APPEL DU MODULE COBDC1  => S.D. BDCL
C ----------------------
      NBFR = 3
      DO 1 I=1,3
         NOFR(I,1) = 2
         NOFR(I,2) = 1
    1 CONTINUE
      NOFR(1,3) = ICHAR4('VN  ')
      NOFR(2,3) = ICHAR4('DX  ')
      NOFR(3,3) = ICHAR4('DY  ')
      NTY    = 2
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
      IC     = 2
      NCLR  = 0 
      ITA5  = 0
      NMTRL = 0
      FONINT = .FALSE.
      CALL COBDC1(M,IC,NBFR,NOFR,NTY,VAL,NCLR,NMTRL,ITA5,ITA5,IEMAIL,
     +     NFMAIL,NIMAIL,IETYNO,NFTYNO,NITYNO,IEMPLR,NFMPLR,NIMPLR,
     +     NFNDL1,NINDL1,NFCOOR,NICOOR,NFBDCL,NIBDCL,NTBDCL,NOPFI,
     +     FONINT,VALCLR,VALCLD,VALCLC)
      CLOSE(NFTAE)
      CLOSE(NFBDCL)
      CLOSE(-NFPOBA)
C
  100 FORMAT(50('*')/' BENCHMARK MODULEF NUMERO 4 : TEST THERMIQUE',     #F
     +  /50('*')//46('*')/' CALCUL ET CONDITIONS AUX LIMITES  '/         #F
     +    46('*'))                                                       #F
C 100 FORMAT(50('*')/' BENCHMARK MODULEF NUMBER 4 : TEST THERMAL  ',     #GB
C    +  /50('*')//46('*')/' COMPUTATION AND BOUNDARY CONDITIONS  '       #GB
C    +  /46('*'))
      END
C
      FUNCTION VALCLR(I,X,Y,Z)
      IF ( I .EQ. 1) THEN
         VALCLR = X*X +(Y-1)*(Y-1)
      ELSE IF ( I .EQ. 2) THEN
         VALCLR = 2*X
      ELSE IF ( I .EQ. 3) THEN
         VALCLR = 2*(Y-1)
      ENDIF
      END
