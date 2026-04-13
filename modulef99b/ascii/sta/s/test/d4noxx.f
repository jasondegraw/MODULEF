      PROGRAM D4NOXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCHMARK MODULEF NUMERO 4 :TEST DE THERMIQUE STATIONNAIRE ( 1986 )
C   ---------------------------      ELEMENT P3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   DATA   : ATTENTION ON CHERCHE A OUVRIR LE FICHIER  D4NOPO.D
C
C
C   S.D.S. : NOPO DE NOM T4NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 01  : MAILLAGE
C  ...................................................................
C
      PARAMETER (LM = 45000)
      COMMON M(LM)
      EXTERNAL FFRONT
      CHARACTER*80 NFI0,NOMFIC,NTITRE,KINFO,BUFFER,MINUSC*1
C
      NNN    = 0
      IMPRE  = 1
      CALL ESPION('D4NOXX')
      CALL INITIS(M,LM,IMPRE,NNN)
C
      BUFFER = KINFO('TESD')
      L = INDEX(BUFFER,' ') - 1
      NFI0 = 'D4NOPO.D' 
      DO 7 I = 1 , 8
         NFI0(I:I) = MINUSC(NFI0(I:I))
    7 CONTINUE
      IF(L.GT.0)THEN
        NOMFIC = BUFFER(1:L)//NFI0(1:8)
      ELSE
        NOMFIC = NFI0(1:8)
      ENDIF
C
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
C
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,'OLD',0)
      REWIND NFDATA
      CALL LECTEU (NFDATA)
      CALL LIBMAJ(NTITRE)
      CALL TITRE(NTITRE)
      CALL APNOPO(M,M,FFRONT)
      CLOSE(NFDATA)
      CALL LIBCOM('RETOUR')
C
  100 FORMAT(50('*')/' BENCHMARK MODULEF NUMERO 4 : TEST THERMIQUE',     #F
     +  /50('*')//36('*')/' GENERATION DU MAILLAGE'/36('*'))             #F
C 100 FORMAT(50('*')/' BENCHMARK MODULEF NUMBER 4 : TEST THERMAL  ',     #GB
C    +  /50('*')//36('*')/' MESH GENERATION '/36('*'))                   #GB
      END
