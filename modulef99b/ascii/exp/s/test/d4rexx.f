      PROGRAM D4REXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BENCHMARK MODULEF NUMERO 4 : TEST DE THERMIQUE STATIONNAIRE ( 1986 )
C   -----------------     ELEMENT  P3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   S.D.E. : TAE BDCL MAIL  DE NOM RESPECTIF T4TAE T4BDCL T4MAIL
C
C   S.D.S. : B DE NOM T4B
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ETAPE NUMERO 04  : RESOLUTION  PAR CHOLESKY
C  ...................................................................
      PARAMETER (LM = 45000)
      COMMON M(LM)
      DOUBLE PRECISION DM
      EQUIVALENCE (M(1),DM)
C
      CHARACTER*72 NOMB,NOMMAI,NOMTAE,NOMBDC
C
      NNN   = 0
      IMPRE = 1
      CALL ESPION('D4REXX')
      CALL INITIS(M,LM,IMPRE,NNN)
C
      NOMB = 'T4B'
      NOMMAI = 'T4MAIL'
      NOMTAE = 'T4TAE'
      NOMBDC = 'T4BDCL'
C
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
C
C APPEL DU MODULE PREPAC  => S.D. MUA INCOMPLETE PAS DE MATRICE A
C ----------------------
      NNOMAX = 0
      ND     = 3
      NCLRL  = 0
      NDSM   = 1
      NCODST = 1
      NTY    = 2
C
      CALL TRUNIT(NFMAIL)
      CALL OUVRIS(NFMAIL,NOMMAI,'OLD,UNFORMATTED',0)
      NIMAIL = 1
      NFNDL1 = 0
      NINDL1 = 1
C
      CALL TRUNIT(NFBDCL)
      CALL OUVRIS(NFBDCL,NOMBDC,'UNFORMATTED,OLD',0)
      NIBDCL = 1
      NFMUA = 0
      NIMUA = 1
      NTMUA = 0
      CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NIMAIL,NFNDL1
     +,NINDL1,NFBDCL,NIBDCL,NFMUA,NIMUA,NTMUA,LBDP,LBDPDL,LNDLMU,LLA,LLB
     +)
C
      CLOSE(NFMAIL)
      CALL TUERSD(M,'MAIL',NIMAIL,0)
C
C APPEL DU MODULE ASSMUA => S.D. MUA AVEC A MATRICE ASSEMBLEE PROFIL
C ----------------------
C
      CALL TRUNIT(NFTAE)
      CALL OUVRIS(NFTAE,NOMTAE,'UNFORMATTED,OLD',0)
      NITAE = 1
      NOT    = 1
      CALL ASSMUA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +            NFMUA,NIMUA)
C
C APPEL DU MODULE ASEMBV  => S.D. B (SECONDS MEMBRES ASSEMBLES)
C  --------------------
      NOT    = 2
      NCODSB = -1
      NFB    = 0
      NIB    = 1
      NTB    = 0
      CALL ASEMBV(M,NOT,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +            NFB,NIB,NTB)
C
C APPEL DU MODULE CLIMPC  => S.D MUA ET B MODIFIEES PAR CONDITIONS
C ---------------------      AUX LIMITES . D.L BLOQUES
      NIVO = 3
      VTG  = 1.
      CALL CLIMPC(M,NIVO,VTG,NFNDL1,NINDL1,NFMUA,NIMUA,NFB,NIB,
     +            NFBDCL,NIBDCL,NFMUA,NIMUA,NFB,NIB)
C
C APPEL DU MODULE CHOLPC  => S.D. MUA CONTIENT L TELLE QUE A=TL*L
C ----------------------
      EPS  = 1.E-15
      NENTRE = 0
      CALL CHOLPC(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUA,NIMUA,NFMUA,NIMUA,
     +            NRETOU)
C
C APPEL DU MODULE DRCHPC  => S.D B CONTIENT LES DEPLACEMENTS
C ----------------------
C
      CALL TRUNIT(NFBS)
      CALL OUVRIS(NFBS,NOMB,'UNFORMATTED',0)
      NIBS = 1
      NIVEAU = 3
      CALL DRCHPC(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFMUA,NIMUA,NFB,NIB,
     +            NFBDCL,NIBDCL,NFBS,NIBS)
      CALL IMB(M,NFB,NIBS,8)
C
      CLOSE(NFTAE)
      CLOSE(NFBDCL)
      CLOSE(NFBS)
C
  100 FORMAT(50('*')/' BENCHMARK MODULEF NUMERO 4 : TEST THERMIQUE',     #F
     +  /50('*')//26('*')/' RESOLUTION '/26('*'))                        #F
C
C 100 FORMAT(50('*')/' BENCHMARK MODULEF NUMBER 4 : TEST THERMAL  ',     #GB
C    +  /50('*')//26('*')/' RESOLUTION '/26('*'))                        #GB
      END
