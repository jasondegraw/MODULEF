      PROGRAM D4COXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCHMARK MODULEF NUMERO 4 : TEST DE THERMIQUE STATIONNAIRE ( 1986 )
C   -----------------     ELEMENT P3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   S.D.E. : NOPO DE NOM T4NOPO
C
C   S.D.S. : MAIL DE NOM T4MAIL
C          : COOR DE NOM T4COOR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 02  : INTERPOLATION P3
C  ...................................................................
C
      PARAMETER (LM = 45000)
      DOUBLE PRECISION DM
      COMMON M(LM)
      EQUIVALENCE (M(1),DM)
C
      CHARACTER*72 NOMNOP,NOMMAI,NOMCOO
      DIMENSION ICODEL(4),NOLC(2),NOSDC(2),NOSC(2)
      LOGICAL FONINT
      EXTERNAL FFRONT
C
      NNN  = 0
      IMPRE= 5
      CALL ESPION('D4COXX')
      CALL INITIS(M,LM,IMPRE,NNN)
C
      NOMNOP = 'T4NOPO'
      NOMMAI = 'T4MAIL'
      NOMCOO = 'T4COOR'
C
C APPEL DU MODULE COMACO  =>  S.D. MAIL ET COOR
C ----------------------
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
C
      NDIM  = 2
      NDSD  = 1
      NBSDC = 0
      NNR   = 2
      NBSC  = 0
      NBLC  = 0
C
C ENTREE DES DONNEES PAR LA BIBLIOTHEQUE
C ---------------------------------------
      IDTECA = 0
      NOMBIB = ICHAR4('THER')
      ICODEL(1) = 1
      ICODEL(2) = ICHAR4('TRIA')
      ICODEL(3) = ICHAR4('2P3D')
      ICODEL(4) = 0
      NPACD  = 1980
      NDCSMC = 10000
C
      CALL TRUNIT(NFNOPO)
      CALL OUVRIS(NFNOPO,NOMNOP,'OLD,UNFORMATTED',0)
      NINOPO = 1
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
C
      FONINT = .FALSE.
      CALL COMACO(M,NDIM,NDSD,NBSDC,NOSDC,NNR,NBSC,NOSC,NBLC,NOLC,
     +   IDTECA,NOMBIB,ICODEL,NOPOEX,NFNOPO,NINOPO,NFMAIL,NIMAIL,
     +   NTMAIL,NOPFI,NFCOOR,NICOOR,NTCOOR,NPACD,NDCSMC,FONINT,FFRONT)
C
      CLOSE(NFNOPO)
      CLOSE(NFCOOR)
      CLOSE(NFMAIL)
C
  100 FORMAT(50('*')/' BENCHMARK MODULEF NUMERO 4 : TEST THERMIQUE',     #F
     +  /50('*')//36('*')/' INTERPOLATION P3 '/36('*'))                  #F
C 100 FORMAT(50('*')/' BENCHMARK MODULEF NUMBER 4 : TEST THERMAL  ',     #GB
C    +  /50('*')//36('*')/' INTERPOLATION P3 '/36('*'))                  #GB
C
      END
