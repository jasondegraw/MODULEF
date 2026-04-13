      SUBROUTINE STRESW(M,DM)
      CHARACTER*72 NOMFIC,OUINON*4,KKCC38*2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C       PROGRAMME D'APPEL DU MODULE STRESS (REMONTEE AUX CONTRAINTES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      LOGICAL ITEST,ISORT
      DOUBLE PRECISION DM(*)
      DIMENSION INDIC(1000),M(*),NN(32)
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,99)
C
      NFB2   = 0
      NIB2   = 1
      NFNDL1 = 0
      NINDL1 = 1
      NFNDL2 = 0
      NINDL2 = 1
      LINDIC = 0
C  ------    CHOIX DES ELEMENTS A SELECTIONNER (I DE ISTRES)    ------
      WRITE (IMPRIM,100)
      CALL LIBENT(ISTRES)
      IF (ISTRES .EQ. 1) THEN
           ISTRES = 100
      ELSE IF (ISTRES .EQ. 2) THEN
C  ------    ELEMENTS DONT LE NUMERO EST COMPRIS ENTRE N1 ET N2 ------
           WRITE (IMPRIM,110)
           CALL LECTU2(1,INDIC(1),INDIC(2))
           LINDIC = 2
           ISTRES = 200
      ELSE IF (ISTRES .EQ. 3) THEN
C  ------    ELEMENTS DONT LES NUMEROS SONT DONNES              ------
           WRITE (IMPRIM,120)
           CALL LIBENT(LINDIC)
           WRITE (IMPRIM,130) LINDIC
           DO 1 J = 1 , LINDIC
             CALL LIBENT(INDIC(J))
    1      CONTINUE
           ISTRES = 300
      ELSE IF (ISTRES .EQ. 4) THEN
C  ------    ELEMENTS APPARTENANT A 1 OU PLUSIEURS SOUS-DOMAINES -----
           WRITE (IMPRIM,140)
           CALL LIBENT(LINDIC)
           WRITE (IMPRIM,150) LINDIC
           DO 2 J = 1 , LINDIC
             CALL LIBENT(INDIC(J))
    2      CONTINUE
           ISTRES = 400
      END IF
C  CALCUL DES DIRECTIONS ET CONTRAINTES PRINCIPALES ?
   20 WRITE(IMPRIM,101)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 20
      IF (ITEST) THEN
         ISTRES = ISTRES + 11
      ELSE
   21    WRITE(IMPRIM,102)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 21
         IF (ITEST) THEN
           ISTRES = ISTRES + 10
         END IF
      END IF
C  ------    LES S.D.E.    ------
    3 WRITE (IMPRIM,180)
      CALL LIBCAR(NOMFIC)
      NFMAIL = 11
      CALL TRUNIT (NFMAIL)
      CALL OUVRIR(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 3
      NIMAIL = 0
C
    5 WRITE (IMPRIM,182)
      CALL LIBCAR(NOMFIC)
      NFTAE  = 13
      CALL TRUNIT (NFTAE)
      CALL OUVRIR(NFTAE,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 5
      NITAE = 0
C  THERMOELASTICITE ?
      ITHERM = 0
    6 WRITE(IMPRIM,1000)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 6
      IF (ITEST) ITHERM = 1
C  SEQUENTIEL OU DIRECT ?
    7 WRITE(IMPRIM,1001)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 7
      IF (ITEST) THEN
           IF(ITHERM .EQ. 1) THEN
C             ACCES DIRECT + THERMOELASTICITE
              CALL INIDIR(2,M)
    8         WRITE (IMPRIM,183)
              CALL LIBCAR(NOMFIC)
              NFB1  = 26
              CALL TRUNIT (NFB1)
              CALL OUVRIR(NFB1,NOMFIC,'OLD,DIRECT',0,IOSTAT)
              IF (IOSTAT.NE.0) GOTO 8
              NFB1 = -NFB1
    9         WRITE (IMPRIM,185)
              CALL LIBCAR(NOMFIC)
              NFB2  = 27
              CALL TRUNIT (NFB2)
              CALL OUVRIR(NFB2,NOMFIC,'OLD,DIRECT',0,IOSTAT)
              IF (IOSTAT.NE.0) GOTO 9
              NFB2 = -NFB2
           ELSE
C             ACCES DIRECT SANS THERMOELASTICITE
              CALL INIDIR(1,M)
   10         WRITE (IMPRIM,183)
              CALL LIBCAR(NOMFIC)
              NFB1  = 26
              CALL TRUNIT (NFB1)
              CALL OUVRIR(NFB1,NOMFIC,'OLD,DIRECT',0,IOSTAT)
              IF (IOSTAT.NE.0) GOTO 10
              NFB1 = -NFB1
           END IF
      ELSE
           IF(ITHERM .EQ. 1) THEN
C             SEQUENTIEL + THERMOELASTICITE
   11         WRITE (IMPRIM,183)
              CALL LIBCAR(NOMFIC)
              NFB1  = 26
              CALL TRUNIT (NFB1)
              CALL OUVRIR(NFB1,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
              IF (IOSTAT.NE.0) GOTO 11
   12         WRITE (IMPRIM,185)
              CALL LIBCAR(NOMFIC)
              NFB2  = 27
              CALL TRUNIT (NFB2)
              CALL OUVRIR(NFB2,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
           ELSE
C             SEQUENTIEL SANS THERMOELASTICITE
   13         WRITE (IMPRIM,183)
              CALL LIBCAR(NOMFIC)
              NFB1  = 26
              CALL TRUNIT (NFB1)
              CALL OUVRIR(NFB1,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
              IF (IOSTAT.NE.0) GOTO 13
           END IF
      END IF
C
C      MISE A JOUR DES NIVEAUX DES S.D
      NIB1 = 0
      NIB2 = 1
      ND = 1
   14 WRITE(IMPRIM,1002)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 14
      IF (ITEST) GO TO 17
C
C  CAS ND = 0 . INITIALISATION MANUELLE DE NNPSEG = NOMBRE DE NOEUDS
C
      ND = 0
      NENDL1 = 0
      NNDL1  = 0
      IANDL1 = 0
      LNDL1  = 0
      NNPSEG = 5000
   15    WRITE (IMPRIM,184)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINDL1)
         NFNDL1  = 14
         CALL TRUNIT (NFNDL1)
         CALL OUVRIR(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 15
C   ND = 0 + THERMOELASTICITE
         IF (ITHERM .EQ. 1) THEN
   16       WRITE (IMPRIM,186)
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NINDL2)
            NFNDL2  = 15
            CALL TRUNIT (NFNDL2)
            CALL OUVRIR(NFNDL2,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
            IF (IOSTAT.NE.0) GOTO 16
         END IF
   17 CONTINUE
C  SD TAES
      WRITE (IMPRIM,190)
      CALL LIBCAR(NOMFIC)
      NITAES = 1
      NFTAES = 23
      NTTAES = 0
      CALL TRUNIT (NFTAES)
      CALL OUVRIS(NFTAES,NOMFIC,'UNFORMATTED',0)
C  SORTIE ECRAN OU FICHIER ?
   18    WRITE(IMPRIM,1006)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 18
         IF (.NOT. ITEST) THEN
            WRITE(IMPRIM,1007)
            CALL LIBCAR(NOMFIC)
            CALL TRUNIT(IIJJ38)
            WRITE (KKCC38,'(I2)') IIJJ38
            CALL OUVRIS(IIJJ38,NOMFIC,' ',0)
            CALL LIBCOM('IMPRIMANTE '//KKCC38)
         END IF
      CALL STRESS(M,M,ISTRES,LINDIC,INDIC,NFB1,NIB1,NFB2,NIB2,NFTAE,
     +            NITAE,NFNDL1,NINDL1,NFNDL2,NINDL2,NFMAIL,NIMAIL,
     +            NFTAES,NITAES,NTTAES)
      IF (.NOT. ITEST) THEN
        CLOSE (IIJJ38)
        CALL LIBCOM('IMPRIMANTE -1')
      END IF
      CLOSE (NFMAIL)
      CLOSE (NFTAE)
      IF ( ND .EQ. 0 ) THEN
         CLOSE (NFNDL1)
         IF ( ITHERM .EQ. 1 ) CLOSE (NFNDL2)
      END IF
      CLOSE (NFTAES)
      CLOSE (ABS(NFB1))
      IF ( ITHERM .EQ. 1 ) CLOSE (ABS(NFB2))
C
C  99 FORMAT(1X,16('*')/' EXECUTING STRESS : ( CALCULUS OF ',           #GB
C    +       'STRESSES )'/1X,16('*')/)                                  #GB
C 100 FORMAT(' -- CHOINCE OF ELEMENTS TO PRINT : '/                     #GB
C    +       '    1 : ALL THE ELEMENTS'/                                #GB
C    +       '    2 : ELEMENTS WITH NUMBERS BETWEEN N1 AND N2'/         #GB
C    +       '    3 : ELEMENTS WITH NUMBERS SPECIFIED BELOW'/           #GB
C    +'    4 : ELEMENTS BELONGING TO ONE OR SEVERAL SUB-DOMAINS')       #GB
C 110 FORMAT(' -- NUMBER OF THE FIRST AND LAST ELEMENT ? ')             #GB
C 120 FORMAT(' -- NUMBER OF ELEMENTS TO PROCESS  ? ')                   #GB
C 130 FORMAT(' -- THE ',I6,' NUMBERS CHOSEN ? ')                        #GB
C 140 FORMAT(' -- NUMBER OF THE SUB-DOMAIN TO PROCESS  ? ')             #GB
C 150 FORMAT(' -- THE NUMBERS OF THE ',I6,' SUB-DOMAINS CHOSEN ? ')     #GB
C 101 FORMAT(' -- CALCULATE THE PRINCIPAL DIRECTIONS (YES-NO) ? ')      #GB
C 102 FORMAT(' -- CALCULATE THE PRINCIPAL STRESSES (YES-NO) ? ')        #GB
C 180 FORMAT(' -- FILE NAME OF THE INPUT D.S. MAIL ? ')                 #GB
C 182 FORMAT(' -- FILE NAME OF THE INPUT D.S. TAE ? '/                  #GB
C    +       '    ** ( ELEMENT ARRAYS )  ')                             #GB
C 183 FORMAT(' -- FILE NAME OF THE INPUT D.S. B  ? '/                   #GB
C    +       '    ** ( DISPLACEMENTS ) ')                               #GB
C 184 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. NDL1 ? '/       #GB
C    +       '    ** THE NUMBER OF D.O.F. IS NOT CONSTANT '/            #GB
C    +       '    ** INPUT D.S. NDL1 ''ELASTIC''')                      #GB
C 185 FORMAT(' -- FILE NAME OF THE INPUT D.S. B ? '/                    #GB
C    +       '    ** ( TEMPERATURES )')                                 #GB
C 186 FORMAT(4X,'-- FILE NAME AND LEVEL OF THE D.S. NDL1 THERMAL ? ',   #GB
C    +       '    ** THE NUMBER OF D.O.F. IS NOT CONSTANT '/            #GB
C    +       '    ** INPUT D.S. NDL1 ''THERMAL''')                      #GB
C 190 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. TAE  ? '/                #GB
C    +  '    ** ( REAL STRESSES )')                                     #GB
C1000 FORMAT(' -- THERMOELASTICITY (YES-NO) ? ')                        #GB
C1001 FORMAT(' -- DISPLACEMENTS ( AND TEMPERATURE ) IN DIRECT ACCESS',  #GB
C    +          ' (YES-NO) ? ')                                         #GB
C1002 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO) ?')#GB
C1006 FORMAT(' -- SCREEN OUTPUT (YES-NO) ? ')                           #GB
C1007 FORMAT(' -- NAME OF PRINT FILE ? ')                               #GB
C
   99 FORMAT(1X,15('*')/' APPEL DE STRESS : ( CALCUL DES ',             #F
     +       'CONTRAINTES )'/1X,15('*')/)                               #F
  100 FORMAT(' -- CHOIX DES ELEMENTS A IMPRIMER : '/                    #F
     +       '    1 : TOUS LES ELEMENTS'/                               #F
     +       '    2 : ELEMENTS DE NUMEROS COMPRIS ENTRE N1 ET N2'/      #F
     +       '    3 : ELEMENTS DE NUMEROS DONNES CI-DESSOUS'/           #F
     +'    4 : ELEMENTS APPARTENANT A UN OU PLUSIEURS SOUS-DOMAINES')   #F
  110 FORMAT(' -- NUMERO DU PREMIER ET DU DERNIER ELEMENT ? ')          #F
  120 FORMAT(' -- NOMBRE D''ELEMENTS A TRAITER  ? ')                    #F
  130 FORMAT(' -- LES ',I6,' NUMEROS CHOISIS ? ')                       #F
  140 FORMAT(' -- NOMBRE DE SOUS-DOMAINES A TRAITER  ? ')               #F
  150 FORMAT(' -- LES NUMEROS DES ',I6,' SOUS-DOMAINES CHOISIS ? ')     #F
  101 FORMAT(' -- CALCUL DES DIRECTIONS PRINCIPALES (OUI-NON) ? ')      #F
  102 FORMAT(' -- CALCUL DES CONTRAINTES PRINCIPALES (OUI-NON) ? ')     #F
  180 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. MAIL ? ')                 #F
  182 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. TAE ? '/                  #F
     +       '    ** ( TABLEAUX ELEMENTAIRES )  ')                      #F
  183 FORMAT(' -- NOM DU FICHIER DE LA S.D.E B  ? '/                    #F
     +       '    ** ( DEPLACEMENTS ) ')                                #F
  184 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. NDL1 ? '/       #F
     +       '    ** LE NOMBRE DE D.L. N''EST PAS CONSTANT '/           #F
     +       '    ** S.D.E. NDL1 ''ELASTIQUE''')                        #F
  185 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. B ? '/                    #F
     +       '    ** ( TEMPERATURES )')                                 #F
  186 FORMAT(4X,'-- NOM ET NIVEAU DE LA SD NDL1 THERMIQUE ? ',          #F
     +       '    ** LE NOMBRE DE D.L. N''EST PAS CONSTANT '/           #F
     +       '    ** S.D.E. NDL1 ''THERMIQUE''')                        #F
  190 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. TAE  ? '/                 #F
     +  '    ** ( CONTRAINTES REELLES )')                               #F
 1000 FORMAT(' -- THERMOELASTICITE (OUI-NON) ? ')                       #F
 1001 FORMAT(' -- DEPLACEMENTS ( ET TEMPERATURE ) EN ACCES DIRECT',     #F
     +          ' (OUI-NON) ? ')                                        #F
 1002 FORMAT(' -- LE NOMBRE DE D.L. PAR NOEUD EST CONSTANT (OUI-NON) ?')#F
 1006 FORMAT(' -- SORTIE SUR ECRAN (OUI-NON) ? ')                       #F
 1007 FORMAT(' -- NOM DU FICHIER D''ECRITURE ? ')                       #F
C
      END
