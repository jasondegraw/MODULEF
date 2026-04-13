      PROGRAM D6NOXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCHMARK MODULEF NUMERO 6 :TEST MECANIQUE DES FLUIDES
C   ---------------------------    NAVIER STOKES DANS UNE CAVITE CARRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   DATA   : ATTENTION ON CHERCHE A OUVRIR LE FICHIER  D6NOPO.D
C
C
C   S.D.S. : NOPO DE NOM T6NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 01  : MAILLAGE
C  ...................................................................
C
      PARAMETER (LM = 45000)
      COMMON M(LM)
      EXTERNAL FFRONT
C
      CHARACTER*80 NOMFIC,NTITRE,KINFO,BUFFER,NFI0,MINUSC*1
C
      CALL ESPION('D6NOXX')
      BUFFER = KINFO('TESD')
      L = INDEX(BUFFER,' ') - 1
      NFI0 = 'D6NOPO.D' 
      DO 7 I = 1 , 8
         NFI0(I:I) = MINUSC(NFI0(I:I))
    7 CONTINUE
      IF(L.GT.0)THEN
        NOMFIC = BUFFER(1:L)//NFI0(1:8)
      ELSE
        NOMFIC = NFI0(1:8)
      ENDIF
C
      NNN    = 0
      IMPRE  = 1
      CALL INITIS(M,LM,IMPRE,NNN)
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
  100 FORMAT(70('*')/' BENCHMARK MODULEF NUMERO 6 :  ',/13X,             #F
     +   'TEST DES EQUATIONS DE NAVIER STOKES DANS UNE CAVITE CARREE'    #F
     +  /70('*')//36('*')/' GENERATION DU MAILLAGE'/36('*'))             #F
C
C 200 FORMAT(70('*')/' BENCHMARK MODULEF NUMBER 6 :'/13X,                #GB
C    +   ' TEST OF NAVIER STOKE EQUATION IN A SQUARE CAVITY  ',          #GB
C    +  /70('*')//36('*')/' MESH GENERATION '/36('*'))                   #GB
      END
