      SUBROUTINE NORMEW(M,DM,SOLEX,DSOLEX)
      CHARACTER*72 NOMFIC,OUINON*4,KKCC38*2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMME D'APPEL DU MODULE NORME (COMPARAISON AVEC SOLUTION EXACTE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      DOUBLE PRECISION DM(*),DSOLEX
      LOGICAL FONINT
      CHARACTER*4 CVIEN
      EXTERNAL SOLEX,DSOLEX
C
      INDICB = 0
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,1000)
C
    9 WRITE(IMPRIM,999)
      CALL LIBMAJ(CVIEN)
      IF (CVIEN(1:1) .EQ. '1') THEN
         IVIEN = 1
C        ----------------------------
C        --- NORME SUR UNE S.D B  ---
C        ----------------------------
    1    WRITE (IMPRIM,1001)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIR(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 1
         CALL SDLEC2(M,NFMAIL,':XTB',IATAB2,LONG2,OUINON,NBTA1,NIMAIL)
         IF(OUINON.NE.'MAIL')GOTO 1
         CALL TUER(':XTB',M)
C
    2    WRITE (IMPRIM,1002)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFCOOR)
         CALL OUVRIR(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         CALL SDLEC2(M,NFCOOR,':XTB',IATAB2,LONG2,OUINON,NBTA1,NICOOR)
         IF(OUINON.NE.'COOR')GOTO 2
         CALL TUER(':XTB',M)
C
C        ---    B SEQUENTIEL
C
    3    WRITE (IMPRIM,1003)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFB)
         CALL OUVRIR(NFB,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 3
         CALL SDLEC2(M,NFB,':XTB',IATAB2,LONG2,OUINON,NBTA1,NIB)
         IF(OUINON.NE.'B   ')GOTO 3
         NDSM = M(IATAB2+2)
         IF(NDSM.NE.1)THEN
            WRITE(IMPRIM,1013)NDSM
            CALL LIBENT(NDSM)
         ENDIF
         CALL TUER(':XTB',M)
    8    WRITE(IMPRIM,1011)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 8
         IF (ITEST) THEN
            INDICB = 1
    7       WRITE (IMPRIM,1010)
            CALL LIBCAR(NOMFIC)
            CALL TRUNIT(NFBS)
            CALL OUVRIR(NFBS,NOMFIC,'UNFORMATTED',0,IOSTAT)
            IF (IOSTAT.NE.0) GOTO 7
            NIBS = MOD(NIB + 1,35)
            WRITE(IMPRIM,1016)NOMFIC
         END IF
         WRITE (IMPRIM,1006)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
C
C        -----     FONCTION INTERPRETEE ?
C
   4     WRITE(IMPRIM,1008)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,FONINT,ISORT)
         IF (ISORT) GO TO 4
         IF (.NOT. FONINT) THEN
            WRITE (IMPRIM,1007)
         ELSE
            CALL NORMIN(M,IVIEN)
         ENDIF
C
C        -------  SORTIE ECRAN OU FICHIER ?
C
  18     WRITE(IMPRIM,1004)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 18
         IF (.NOT. ITEST) THEN
            WRITE(IMPRIM,1005)
            CALL LIBCAR(NOMFIC)
            CALL TRUNIT(IIJJ38)
            WRITE (KKCC38,'(I2)') IIJJ38
            CALL OUVRIS(IIJJ38,NOMFIC,' ',0)
            CALL LIBCOM('IMPRIMANTE '//KKCC38)
         END IF
         CALL NORME(M,M,M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFB,NIB,
     +              NFBS,NIBS,INDICB,NDSM,FONINT,SOLEX,DSOLEX)
         CLOSE (NFMAIL)
         CLOSE (NFCOOR)
         CLOSE (NFB)
         IF (NFBS .NE. 0) CLOSE (NFBS)
      ELSE IF(CVIEN(1:1) .EQ. '2')THEN
         IVIEN = 2
C        --------------------
C        ---   NORME TAE  ---
C        --------------------
   13    WRITE(IMPRIM,998)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFTAE)
         CALL OUVRIR(NFTAE,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF(IOSTAT.NE.0)GOTO 13
         WRITE(IMPRIM,1018)
         CALL LIBENT(NSM)
         WRITE (IMPRIM,1020)
         CALL LIBENT(NC1)
         IF(NSM.NE.1)THEN
            WRITE(IMPRIM,1012)
            CALL LIBENT(NSM)
         ENDIF
         CALL SDLEC2(M,NFTAE,':XTB',IATAE2,LONG2,OUINON,NBTA1,NITAE)
         IF(OUINON.NE.'TAE ')GOTO 13
         NTACE   = M(IATAE2+2)
         IF (NTACE .NE. 1) THEN
            WRITE(IMPRIM,1014)
            CALL ARRET(1014)
         ENDIF
         CALL TUER(':XTB',M)
   38    WRITE(IMPRIM,1011)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 38
         IF (ITEST) THEN
            INDICB = 1
   37       WRITE (IMPRIM,1021)
            CALL LIBCAR(NOMFIC)
            CALL TRUNIT(NFTAES)
            CALL OUVRIR(NFTAES,NOMFIC,'UNFORMATTED',0,IOSTAT)
            IF (IOSTAT.NE.0) GOTO 37
            NITAES = MOD(NITAE + 1,35)
         END IF
         WRITE (IMPRIM,1006)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
C
C        ---   FONCTION INTERPRETEE ?
C
   16    WRITE(IMPRIM,1008)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,FONINT,ISORT)
         IF (ISORT) GO TO 16
         IF (.NOT. FONINT) THEN
            WRITE (IMPRIM,1007)
         ELSE
            CALL NORMIN(M,IVIEN)
         ENDIF
C
C        ---  SORTIE ECRAN OU FICHIER ?
C
  19     WRITE(IMPRIM,1004)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 19
         IF (.NOT. ITEST) THEN
            WRITE(IMPRIM,1005)
            CALL LIBCAR(NOMFIC)
            CALL TRUNIT(IIJJ38)
            WRITE (KKCC38,'(I2)') IIJJ38
            CALL OUVRIS(IIJJ38,NOMFIC,' ',0)
            CALL LIBCOM('IMPRIMANTE '//KKCC38)
         END IF
         CALL NORTAE(M,M,M,NFTAE,NITAE,NFTAES,NITAES,INDICB,
     +                     FONINT,SOLEX,DSOLEX,NSM,NC1)
         CLOSE (NFTAE)
         CLOSE (NFTAES)
       ELSE IF(CVIEN(1:1).EQ. '3')THEN
         IVIEN = 3
C        --------------------------
C        ---   NORME ENERGIE    ---
C        --------------------------
   10    WRITE (IMPRIM,1001)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIR(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 10
         CALL SDLEC2(M,NFMAIL,':XTB',IATAB2,LONG2,OUINON,NBTA1,NIMAIL)
         IF(OUINON.NE.'MAIL')GOTO 10
         CALL TUER(':XTB',M)
C
   11    WRITE (IMPRIM,1002)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFCOOR)
         CALL OUVRIR(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 11
         CALL SDLEC2(M,NFCOOR,':XTB',IATAB2,LONG2,OUINON,NBTA1,NICOOR)
         IF(OUINON.NE.'COOR')GOTO 11
         CALL TUER(':XTB',M)
C
C        ---    B SEQUENTIEL
C
   12    WRITE (IMPRIM,1003)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFB)
         CALL OUVRIR(NFB,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 12
         CALL SDLEC2(M,NFB,':XTB',IATAB2,LONG2,OUINON,NBTA1,NIB)
         IF(OUINON.NE.'B   ')GOTO 12
         NDSM = M(IATAB2+2)
         IF(NDSM.NE.1)THEN
            WRITE(IMPRIM,1013)NDSM
            CALL LIBENT(NDSM)
         ENDIF
         CALL TUER(':XTB',M)
 14      WRITE(IMPRIM,998)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFTAE)
         CALL OUVRIR(NFTAE,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         CALL SDLEC2(M,NFTAE,':XTB',IATAE2,LONG2,OUINON,NBTA1,NITAE)
         IF(OUINON.NE.'TAE ')GOTO 14
         NTACE   = M(IATAE2+11)
         IF (NTACE .EQ. 0) THEN
            WRITE(IMPRIM,1015)
            CALL ARRET(1015)
         ENDIF
         CALL TUER(':XTB',M)
         WRITE (IMPRIM,1006)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
C
C         ----   FONCTION INTERPRETEE ?
C
  17     WRITE(IMPRIM,1008)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,FONINT,ISORT)
         IF (ISORT) GO TO 17
         IF (.NOT. FONINT) THEN
            WRITE (IMPRIM,1007)
         ELSE
            CALL NORMIN(M,IVIEN)
         ENDIF
         CALL ENERGI(M,M,M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFB,NIB,
     +                     NFTAE,NITAE,NDSM,FONINT,SOLEX,DSOLEX)
         CLOSE (NFMAIL)
         CLOSE (NFCOOR)
         CLOSE (NFTAE)
         CLOSE (NFB)
      ELSE IF(CVIEN(1:1) .EQ. '0' .OR. CVIEN(1:1) .EQ. 'F' )THEN
C        -------------------------
C        ---   ARRET DEMANDE   ---
C        -------------------------
        STOP
      ELSE
         WRITE(IMPRIM,1017)CVIEN
      ENDIF
      IF (.NOT. ITEST) THEN
         CLOSE (IIJJ38)
         CALL LIBCOM('IMPRIMANTE -1')
      END IF
      GO TO 9
C
C 998 FORMAT(' -- FILE NAME OF THE INPUT D.S. TAE ? ')                  #GB
C 999 FORMAT(' -- EXIT                          : 0 ?'/                 #GB
C    +       ' -- NORM RELATIVE TO A D.S.  B    : 1 ?'/                 #GB
C    +       ' --  "      "     TO A D.S. TAE   : 2 ?'/                 #GB
C    +       ' --                (STRESSES)          '/                 #GB
C    +       ' -- ENERGY NORM                   : 3 ?')                 #GB
C1000 FORMAT(1X,13('*')/' EXECUTE NORME : ( TEST WITH AN EXACT',        #GB
C    +       ' SOLUTION )'/1X,13('*')/)                                 #GB
C1001 FORMAT(' -- FILE NAME OF THE INPUT D.S. MAIL ? ')                 #GB
C1002 FORMAT(' -- FILE NAME OF THE INPUT D.S. COOR ? ')                 #GB
C1003 FORMAT(' -- FILE NAME OF THE INPUT D.S. B (SOLUTION) ? ',/,       #GB
C    +       '    %% THE D.S. B MUST BE IN SEQUENTIAL ACCESS')          #GB
C1004 FORMAT(' -- SCREEN OUTPUT (YES-NO) ? ')                           #GB
C1005 FORMAT(' -- NAME OF OUTPUT FILE ? ')                              #GB
C1006 FORMAT(' -- PRINT PARAMETER ? ')                                  #GB
C1007 FORMAT(' ** SUPPLY THE SUBROUTINE SOLEX(I,X,Y,Z) IN REEL SIMPLE'  #GB
C    +   /'               OR         DSOLEX('''') IN DOUBLE PRECISION'  #GB
C    +   /'   IT CONTAINS THE ANALYTICAL EXPRESSION OF THE SOLUTION')   #GB
C1008 FORMAT(' -- WOULD YOU LIKE TO USE INTERPRETED FUNCTIONS ',        #GB
C    +          '(YES-NO) ?')                                           #GB
C1010 FORMAT(' -- FILE NAME OF THE INPUT D.S. B (RESULTS) ? ')          #GB
C1011 FORMAT(' -- WOULD YOU LIKE TO STORE THE ERROR (YES-NO) ? ')       #GB
C1012 FORMAT(' -- NUMBER OF LOAD CASES TO PROCESS ?')                   #GB
C1013 FORMAT(' -- THE D.S. B CONTAINS ',I4,' CASES OF SOLUTIONS',/,     #GB
C    +       '    NUMBER OF THE LOAD CASE TO EXTRACT : ?')              #GB
C1014 FORMAT(' %% THE TAE CONTAINS MORE (OR LESS) THAN ONE ASSOCIATED', #GB
C    +       ' ARRAY')                                                  #GB
C1015 FORMAT(' %% THE TAE DOES NOT CONTAIN THE ELEMENT STIFFNESS !!')   #GB
C1016 FORMAT(1X,'TABLE B4 OF THE D.S.',A,/,                             #GB
C    +   ' CONTAINS 3 NDSM :       1 : ABSOLUTE ERROR',/,               #GB
C    +   '                         2 : RELATIVE ERROR',/,               #GB
C    +   '                         3 : EXACT SOLUTION')                 #GB
C1017 FORMAT(1X,'%%NORMEW: OPTION: ',A,' NOT IDENTIFIED')               #GB
C1018 FORMAT(1X,'  NUMBER OF LOAD CASES ?')                             #GB
C1020 FORMAT(1X,'  NUMBER OF STRESS COMPONENTS ?')                      #GB
C1021 FORMAT(' --  FILE NAME OF THE OUTPUT D.S. TAE (RESULTS) ? ')      #GB
C
  998 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. TAE ? ')                  #F
  999 FORMAT(' -- FINIR                            : 0 ?'/              #F
     +       ' -- NORME RELATIVE A UNE S.D.E  B    : 1 ?'/              #F
     +       ' --  "      "      A UNE S.D.E  TAE  : 2 ?'/              #F
     +       ' --                   (CONTRAINTES)       '/              #F
     +       ' -- NORME ENERGIE                    : 3 ?')              #F
 1000 FORMAT(1X,14('*')/' APPEL DE NORME : ( TEST AVEC SOLUTION ',      #F
     +       'EXACTE )'/1X,14('*')/)                                    #F
 1001 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. MAIL ? ')                 #F
 1002 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. COOR ? ')                 #F
 1003 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. B (SOLUTION) ? ',/,       #F
     +       '    %% LA SDB DOIT ETRE EN ACCES SEQUENTIEL')             #F
 1004 FORMAT(' -- SORTIE SUR ECRAN (OUI-NON) ? ')                       #F
 1005 FORMAT(' -- NOM DU FICHIER D''ECRITURE ? ')                       #F
 1006 FORMAT(' -- PARAMETRE D''IMPRESSION ? ')                          #F
 1007 FORMAT(' ** FOURNIR LA SUBROUTINE SOLEX(I,X,Y,Z) EN REEL SIMPLE'  #F
     +   /'              OU        DSOLEX('''') EN DOUBLE PRECISION'    #F
     +   /'   ELLE CONTIENT L''EXPRESSION ANALYTIQUE DE LA SOLUTION')   #F
 1008 FORMAT(' -- VOULEZ-VOUS UTILISER LES FONCTIONS INTERPRETEES ',    #F
     +          '(OUI-NON) ?')                                          #F
 1010 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. B (RESULTATS) ? ')        #F
 1011 FORMAT(' -- VOULEZ VOUS STOKER L''ERREUR (OUI - NON) ? ')         #F
 1012 FORMAT(' -- NUMERO DU CAS DE CHARGE A TRAITER ?')                 #F
 1013 FORMAT(' -- LA SDB CONTIENT ',I4,' CAS SOLUTIONS',/,              #F
     +       '    NUMERO DU CAS DE CHARGE A RETENIR : ??')              #F
 1014 FORMAT(' %% LA TAE CONTIENT PLUS (OU MOINS) D''UN TABLEAU ',      #F
     +       'ASSOCIE')                                                 #F
 1015 FORMAT(' %% LA TAE NE CONTIENT PAS LES RIGIDITES ELEMENTAIRES !!')#F
 1016 FORMAT(1X,'LE TABLEAU B4 DE LA SD.',A,/,                          #F
     +   ' CONTIENT 3 NDSM :       1 : ERREUR ABSOLUE',/,               #F
     +   '                         2 : ERREUR RELATIVE',/,              #F
     +   '                         3 : SOLUTION EXACTE')                #F
 1017 FORMAT(1X,'%%NORMEW: OPTION: ',A,' NON IDENTIFIEE')               #F
 1018 FORMAT(1X,'  NOMBRE DE CAS DE CHARGES ?')                         #F
 1020 FORMAT(1X,'  NOMBRE DE COMPOSANTES DES CONTRAINTES ?')            #F
 1021 FORMAT(' --  NOM DU FICHIER DE LA S.D.S. TAE (RESULTATS) ? ')     #F
C
      END
