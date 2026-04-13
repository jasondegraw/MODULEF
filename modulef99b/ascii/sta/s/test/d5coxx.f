      PROGRAM D5COXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   TEST D'ELASTICITE  DEFORMATIONS-CONTRAINTES PLANES  ( 1986 )
C   -----------------     ELEMENT  P2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   S.D.E. : NOPO  DE NOM T5NOPO
C
C   S.D.S. : MAIL COOR DE NOM T5MAIL ET T5COOR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PASSAGE NUMERO 03  : INTERPOLATION P2 DE LA FLECHE
C  ...................................................................
      PARAMETER (LM = 45000)
      DOUBLE PRECISION DM
      COMMON M(LM)
      EQUIVALENCE (M(1),DM)
C
      DIMENSION ICODEL(4),NOSDC(2),NOSC(2),NOLC(2)
      CHARACTER*72 NOMNOP,NOMMAI,NOMCOO
      LOGICAL FONINT
      EXTERNAL FFRONT
C
C
      NNN   = 0
      IMPRE = 5
      CALL ESPION('D5COXX')
      CALL INITIS(M,LM,IMPRE,NNN)
C
C APPEL DU MODULE COMACO  =>  S.D. MAIL ET COOR
C ----------------------
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
C
      NOMNOP = 'T5NOPO'
      NOMMAI = 'T5MAIL'
      NOMCOO = 'T5COOR'
C
      NDIM = 2
      NDSD = 1
      NBSDC = 0
      NNR  = 3
      NBSC = 0
      NBLC = 0
C
C ENTREE DES DONNEES PAR LA BIBLIOTHEQUE
C --------------------------------------
      IDTECA = 0
      NOMBIB = ICHAR4('ELAS')
      ICODEL(1) = 1
      ICODEL(2) = ICHAR4('TRIA')
      ICODEL(3) = ICHAR4('2P2D')
      ICODEL(4) = 0
      NPACD  = 1980
      NDCSMC = 10000
C
      CALL TRUNIT(NFNOPO)
      CALL OUVRIS(NFNOPO,NOMNOP,'OLD,UNFORMATTED',0)
      NINOPO = 0
      NOPOEX = 1
C
      CALL TRUNIT(NFMAIL)
      CALL OUVRIS(NFMAIL,NOMMAI,'UNFORMATTED',0)
      NIMAIL = 1
      NTMAIL = 0
      NOPFI  = 0
C
      CALL TRUNIT(NFCOOR)
      CALL OUVRIS(NFCOOR,NOMCOO,'UNFORMATTED',0)
      NICOOR = 1
      NTCOOR = 0
      FONINT = .FALSE.
      CALL COMACO(M,NDIM,NDSD,NBSDC,NOSDC,NNR,NBSC,NOSC,NBLC,NOLC,
     +   IDTECA,NOMBIB,ICODEL,NOPOEX,NFNOPO,NINOPO,NFMAIL,NIMAIL,
     +   NTMAIL,NOPFI,NFCOOR,NICOOR,NTCOOR,NPACD,NDCSMC,FONINT,FFRONT)
      CLOSE(NFNOPO)
      CLOSE(NFCOOR)
      CLOSE(NFMAIL)
C
  100 FORMAT(50('*')/' BENCHMARK MODULEF NUMERO 5 : TEST D''ELASTICITE', #F
     +  /50('*')//36('*')/' INTERPOLATION P2 '/36('*'))                  #F
  200 FORMAT(50('*')/' BENCHMARK MODULEF NUMBER 5 : TEST OF ELASTICITY', #GB
     +  /50('*')//36('*')/' INTERPOLATION P2 '/36('*'))                  #GB
      END
