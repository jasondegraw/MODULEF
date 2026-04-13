      SUBROUTINE SYFXEW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES MODES A INTERFACE FIXE PAR APPEL DE SECINV
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CE PROGRAMME DOIT ETRE EXECUTE APRES LE PROGRAMME DE PREPARATION
C  PRSYNM QUI CONSTRUIT LES S.D  MUA RAIDUER ET MASSE, BDCL ET NDL1.
C
C  EN SORTIE ON OBTIENT UNE S.D B PAR SOUS DOMAINE DE NOM,
C  NOMG.BF.0001, ...
C
C  CARTE DES DONNEES A FOURNIR
C    NOM GENERIQUE                              -- NOMG
C    NOMBRE DE SOUS DOMAINES                    -- NDSD
C    NOMBRE DE VALEURS PROPRES A CALCULER       -- NROOT
C    NOMBRE CONSTANT DE DEGRES DE LIBERTE PAR
C    NOEUD ( 0 SINON )                          -- ND
C    TRANSLATION                                -- TETA
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FREDERIC D HENNEZEL INRIA  1991
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER(NBRESD = 16)
      CHARACTER NOMFIC*72,NOMUAM*72,NOMUAK*72,NOBS*72,NOMSD*4
      CHARACTER NOMG*72,NOMFSD*80,NOBDCL*72,NONDL1*72
      DIMENSION M(*),NFMUAM(NBRESD),NFMUAK(NBRESD),NFBDCL(NBRESD),
     +      NFNDL1(NBRESD),NFBS(NBRESD)
      DOUBLE PRECISION DM(*)
      LOGICAL ITEST
C
  100 FORMAT(1X,48('*')/' APPEL DES CALCULS',                           #F
     + ' POUR LES MODES A INTERFACE FIXE '/1X,48('*')/)                 #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  120 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  140 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')        #F
C 100 FORMAT(1X,40('*')/' CALL FOR THE COMPUTATION',                    #GB
C    + ' OF FIXED INTERFACE MODES'/1X,48('*')/)                         #GB
C 110 FORMAT(' %% INCORRECT ANSWER')                                    #GB
C 120 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 140 FORMAT(' -- PRINTING PARAMETER ? ')                               #GB
C
      IMPRIM = IINFO('I')
C
      WRITE (IMPRIM,100)
C
 1    CONTINUE
 2       WRITE (IMPRIM,120)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT(NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE (IMPRIM,140)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         REWIND NFDATA
         CALL LECTEU(NFDATA)
C
         CALL LIBCAR(NOMG)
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
         NOMSD  = 'BF  '
         NOBS = NOMFSD(NOMG,NOMSD)
         JJBS = INDEX(NOBS,' ')
C
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         CALL LIBENT(NDSD)
         CALL LIBENT(NROOT)
         CALL LIBENT(ND)
         IF (ND.EQ.0) THEN
            NOMSD  = 'NDL1'
            NONDL1 = NOMFSD(NOMG,NOMSD)
            JJNDL1 = INDEX(NONDL1,' ')
         ENDIF
         CALL LIBRSP(TETA)
         CLOSE (NFDATA)
C
         DO 11 NDS =1,NDSD
C
            WRITE(NOMUAM(JJMUAM:JJMUAM+4),'(A,I4.4)') '.',NDS
            CALL TRUNIT (NFMUAM(NDS) )
            CALL OUVRIS(NFMUAM(NDS),NOMUAM,'UNFORMATTED',0)
C
            WRITE(NOMUAK(JJMUAK:JJMUAK+4),'(A,I4.4)') '.',NDS
            CALL TRUNIT (NFMUAK(NDS) )
            CALL OUVRIS(NFMUAK(NDS),NOMUAK,'UNFORMATTED',0)
C
            WRITE(NOBDCL(JJBDCL:JJBDCL+4),'(A,I4.4)') '.',NDS
            CALL TRUNIT (NFBDCL(NDS) )
            CALL OUVRIS(NFBDCL(NDS),NOBDCL,'UNFORMATTED',0)
C
            WRITE(NOBS(JJBS:JJBS+4),'(A,I4.4)') '.',NDS
            CALL TRUNIT (NFBS(NDS))
            CALL OUVRIS(NFBS(NDS),NOBS,'UNFORMATTED',0)
C
           IF (ND.EQ.0) THEN
            WRITE(NONDL1(JJNDL1:JJNDL1+4),'(A,I4.4)') '.',NDS
            CALL TRUNIT (NFNDL1(NDS))
            CALL OUVRIS(NFNDL1(NDS),NONDL1,'UNFORMATTED',0)
           ENDIF
C
C     SECANTE INVERSE
C
           NCL    = 1
           NEBER  = 0
           NFVVPR = 0
           NIVVPR = 1
           NTVVPR = 0
           CALL TRUNIT(NFMUSA)
           CALL OUVRIR(NFMUSA,' ','SCRATCH,UNFORMATTED',0,IOSTAT)
           CALL SECINV(M,NROOT,EIGMAX,NCL,NEBER,TETA,NFNDL1(NDS),1,
     +                NFBDCL(NDS),1,NFMUAK(NDS),1,NFMUAM(NDS),2,
     +                NFVVPR,NIVVPR,NTVVPR,NVALPO,NFMUSA)
           CLOSE (NFMUSA)
C
C APPEL DE COBVVW
C
         IVEC  = 0
         ITEST = .TRUE.
         CALL COBVVP(M,M,M,NFVVPR,NIVVPR,IVEC,NFBS(NDS),1,ND,ITEST)
         IF (ND.EQ.0) CLOSE (NFNDL1(NDS))
         IF (NCL.EQ.1) CLOSE (NFBDCL(NDS))
         CLOSE (NFMUAM(NDS))
         CLOSE (NFMUAK(NDS))
         CLOSE (NFBS(NDS))
 11   CONTINUE
      END
