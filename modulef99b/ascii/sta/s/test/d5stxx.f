      PROGRAM D5STXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCMARK MODULEF NUMERO 5 : TEST D'ELASTICITE
C                     DEFORMATIONS-CONTRAINTES PLANES  ( 1986 )
C   -----------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   S.D.E. : MAIL B TAE DE NOM T5MAIL T5B ET T5TAE
C
C   S.D.S. : TAE DE NOM T5TAES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 5  : CONTRAINTE P2 DE LA FLECHE
C  ...................................................................
      PARAMETER ( LM = 45000)
      COMMON M(LM)
      DOUBLE PRECISION DM
      EQUIVALENCE (M(1),DM)
C
      CHARACTER*72 NOMB,NOMMAI,NOMTAE,NOMTAS
      DIMENSION INDIC(2)
C
      NNN  = 0
      IMPRE= 6
      CALL ESPION('D5STXX')
      CALL INITIS(M,LM,IMPRE,NNN)
C
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
C
      NOMMAI = 'T5MAIL'
      NOMB   = 'T5B'
      NOMTAE = 'T5TAE'
      NOMTAS = 'T5TAES'
C
C APPEL DU MODULE STRESS
C -----------------------
C LA S.D TAE DE NIVEAU NITAES CONTIENT LES CONTRAINTES
C
C     ISTRES : NUMERO D'OPTION POUR L'IMPRESSION DES CONTRAINTES
C            ISTRES = IJK ( VOIR BROCHURE )
C
      ISTRES = 200
      LINDIC = 2
      INDIC(1) = 1
      INDIC(2) = 10
C
      CALL TRUNIT(NFBE)
      CALL OUVRIS(NFBE,NOMB,'OLD,UNFORMATTED',0)
      NIBE   = 1
      NFBT   = 0
      NIBT   = 0
C
      CALL TRUNIT(NFTAE)
      CALL OUVRIS(NFTAE,NOMTAE,'UNFORMATTED',0)
      NITAE  = 1
      NFNDL1 = 0
      NINDL1 = 0
      NFNDL2 = 0
      NINDL2 = 0
C
      CALL TRUNIT(NFMAIL)
      CALL OUVRIS(NFMAIL,NOMMAI,'OLD,UNFORMATTED',0)
      NIMAIL = 1
C
      CALL TRUNIT(NFTAES)
      CALL OUVRIS(NFTAES,NOMTAS,'UNFORMATTED',0)
      NITAES = 2
      NTTAES = 0
C
      CALL STRESS(M,M,ISTRES,LINDIC,INDIC,NFBE,NIBE,NFBT,NIBT,
     +            NFTAE,NITAE,NFNDL1,NINDL1,NFNDL2,NINDL2,
     +            NFMAIL,NIMAIL,NFTAES,NITAES,NTTAES)
C
C  VISUALISATION
C  -------------
      WRITE(IMPRIM,200)
C
      CLOSE(NFBE)
      CLOSE(NFMAIL)
      CLOSE(NFTAES)
C
  100 FORMAT(50('*')/' BENCHMARK MODULEF NUMERO 5 : TEST D''ELASTICITE', #F
     +  /50('*')//36('*')/' CALCUL DES CONTRAINTES '/36('*'))            #F
  200 FORMAT('  LA VISUALISATION DES CONTRAINTES SE FERA PAR APPEL '     #F
     +,'CONVERSATIONNEL DE TRSTXX (BIBL. PPAL)')                         #F
C
C 100 FORMAT(50('*')/' BENCHMARK MODULEF NUMBER 5 : TEST OF ELASTICITY', #GB
C    +  /50('*')//36('*')/' COMPUTATION OF THE STRESS  '/36('*'))        #GB
C 200 FORMAT('  THE SIGHT OF THE STRESS WILL DO BY THE ',                #GB
C    +        ' PREPROCESSOR TRSTXX (BIBL. PPAL)')                       #GB
      END
