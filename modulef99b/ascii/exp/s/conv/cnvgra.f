      SUBROUTINE CNVGRA(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE ( PREPGC -->
C  ---     GRADIENT CONJUGUE FICHIER SEQUENTIEL ET M.C. )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C                MISE A JOUR MARINA VIDRASCU INRIA 1991
C  ...................................................................
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOMSD*4,NOMMOD*6
      LOGICAL ITEST,ISORT
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DES MODULES PREPGC , ASMAGC , ASEMBV , CLIMGCC , SIMPGC ,
C                    SSORGC , FAINGC , CCAMAT , ICHRGC , GCDIAG ,IMB
C  ---------------------------------------------------------------
      NOMSD = 'NOPO'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NINOPO = 1
      WRITE (NFDATA,520) NOMFIC,NINOPO,NOMSD
C
      WRITE (IMPRIM,130)
      CALL LECTU2(1,NDSM,NTYP)
   17 WRITE (IMPRIM,210)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 17
      IF ( ITEST ) THEN
         WRITE (IMPRIM,215)
         CALL LIBENT(ND)
      ELSE
         ND = 0
      END IF
      WRITE (NFDATA,500) NDSM,NTYP,ND
      IF ( ND .EQ. 0 ) THEN
         NOMSD = 'NDL1'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         NINDL1 = 1
         WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
      END IF
C
      NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NITAE = 1
      WRITE (NFDATA,520) NOMFIC,NITAE,NOMSD
C
   18 WRITE (IMPRIM,220)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 18
      IF ( ITEST ) THEN
         IEBDCL = 1
         NOMSD = 'BDCL'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         NIBDCL = 1
         WRITE (NFDATA,530) IEBDCL
         WRITE (NFDATA,520) NOMFIC,NIBDCL,NOMSD
   19    WRITE (IMPRIM,225)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 19
         NCLRL = 0
         IF (ITEST) NCLRL = 1
         WRITE(NFDATA,525) NCLRL
      ELSE
         IEBDCL = 0
         WRITE (NFDATA,530) IEBDCL
      END IF
C
      NOMSD = 'B   '
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      NIBS = 1
      WRITE (NFDATA,520) NOMFIC,NIBS,NOMSD
      WRITE (IMPRIM,140)
      CALL LIBENT(IMPRB)
      WRITE (NFDATA,540) IMPRB
C
      WRITE (IMPRIM,600)
   20 CONTINUE
      WRITE (IMPRIM,602)
C
      CALL LECTU1(1,IEMETH)
      WRITE (NFDATA,550) IEMETH
         IF (IEMETH .EQ. 0)  THEN
            NOMMOD ='SIMPGC'
            WRITE (IMPRIM,660) NOMMOD
            WRITE (IMPRIM,605)
            CALL LIBRSP(EPS)
            WRITE (NFDATA,560) EPS
         ELSE IF (IEMETH.EQ.1) THEN
           NOMMOD='SSORGC'
           WRITE (IMPRIM,660) NOMMOD
           WRITE (IMPRIM,605)
           CALL LIBRSP(EPS)
   31      CONTINUE
           WRITE(IMPRIM,606)
           CALL LIBRSP(OMEGA)
           IF (OMEGA.GT.0.AND.OMEGA.LT.2) THEN
               WRITE (NFDATA,570) EPS,OMEGA
           ELSE
               WRITE (IMPRIM,650)
               GOTO 31
           END IF
         ELSE IF (IEMETH .EQ. 2 .OR. IEMETH .EQ. 3 .OR.
     +            IEMETH .EQ. 5 .OR. IEMETH .EQ. 6 ) THEN
           NOMMOD='ICHRGC'
           WRITE (IMPRIM,660) NOMMOD
           IF (IEMETH.EQ.2 .OR. IEMETH .EQ. 5) THEN
              NFACTO = 1
           ELSE
              NFACTO = 2
           END IF
           WRITE (NFDATA,580) NFACTO
C
           IF (IEMETH .EQ. 5 .OR. IEMETH .EQ. 6) THEN
               WRITE (IMPRIM,661)
               CALL LIBENT(NIVEAU)
               WRITE (NFDATA,581) NIVEAU
           END IF
C
           IECOMP = 0
  30       WRITE (IMPRIM,607)
           CALL LIBMAJ(OUINON)
           CALL REPONS(OUINON,ITEST,ISORT)
           IF (ISORT) GOTO 30
           RAPORT = 0.
           IF (ITEST) THEN
              IECOMP=1
              WRITE (IMPRIM,610)
              CALL LIBRSP(RAPORT)
           END IF
           WRITE (NFDATA,590) IECOMP,RAPORT
           WRITE (IMPRIM,605)
           CALL LIBRSP(EPS)
           WRITE (NFDATA,560) EPS
       ELSE IF (IEMETH .EQ. 4) THEN
            NOMMOD='GCDIAG'
            WRITE (IMPRIM,660) NOMMOD
            WRITE (IMPRIM,605)
            CALL LIBRSP(EPS)
            WRITE (NFDATA,560) EPS
       ELSE
           WRITE(IMPRIM,650)
           BACKSPACE NFDATA
           GOTO 20
      END IF
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(1X,78('*')/' CONVERSATIONAL DATA CREATION FOR THE '/       #GB
C    +   ' CONJUGATE GRADIENT SEQUENCE (SEQUENTIAL)'/1X,78('*'))        #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' -- FILE NAME OF THE INPUT D.S. ',A,' ?')                 #GB
C 125 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. ',A,' ?')                #GB
C 130 FORMAT(' -- NUMBER OF LOAD CASES         (NDSM) ?'/               #GB
C    +       ' -- TYPE OF PROBLEM VALUES       (NTYP) ?')               #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT ',          #GB
C    +       '(YES-NO) ? ')                                             #GB
C 215 FORMAT(' -- NUMBER OF D.O.F. PER NODE ?')                         #GB
C                                                                       #GB
C 220 FORMAT(' -- ARE THE IMPOSED BOUNDARY CONDITIONS ',                #GB
C    +       '(YES-NO) ?')                                              #GB
C 225 FORMAT(' -- ARE THERE LINEAR RELATIONS (YES-NO) ?')               #GB
C 140 FORMAT(' -- PRINT PARAMETER OF THE SOLUTION ?')                   #GB
C 600 FORMAT(' ** CHOICE OF  SOLUTION METHOD ** ')                      #GB
C 602 FORMAT(' ** THE POSSIBLE METHODS ** '/                            #GB
C    +   ' METHOD WITHOUT PRECONDITIONING                      : 0'/    #GB
C    +   ' PRECONDITIONING : RELAXATION                        : 1'/    #GB
C    +   ' PRECONDITIONING : INCOMPLETE CHOLESKY FACTORISATION : 2'/    #GB
C    +   ' PRECONDITIONING : INCOMPLETE CROUT FACTORISATION    : 3'/    #GB
C    +   ' PRECONDITIONING : DIAGONAL                          : 4'/    #GB
C    +   ' PRECONDITIONING : INCOMPLETE CHOLESKY FACTORISATION'         #GB
C    +   ,'WITH FILLIN : 5'/                                            #GB
C    +   ' PRECONDITIONING : INCOMPLETE CROUT FACTORISATION   '         #GB
C    +   ,'WITH FILLIN : 6'/)                                           #GB
C 605 FORMAT(' -- PARAMETER TO TERMINATE ITERATIONS   (EPS) (1.E-4) ? ')#GB
C 606 FORMAT(' -- RELAXATION PARAMETER              (OMEGA) (0<*<2) ? ')#GB
C 607 FORMAT(' -- COMPRESS THE PRECONDITIONING MATRIX ',                #GB
C    +       '(YES-NO) ?')                                              #GB
C 610 FORMAT(' -- VALUE OF THE COMPRESSION RATIO (RAPORT) ?')           #GB
C 650 FORMAT(' %% RESPONSE INCORRECT ')                                 #GB
C 660 FORMAT(' ** CALL MODULE : ',A)                                    #GB
C 661 FORMAT(' -- LEVEL OF FACTORISATION (NIVEAU) ?')                   #GB
C 500 FORMAT(3I6,T40,'$ NDSM NTYP ND ')                                 #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME '                                    #GB
C    +       /,I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 525 FORMAT(I6,T40,'$ 1 IF BOUNDARY CONDITIONS I.T.O. LINEAR ',        #GB
C    +       'RELATIONS EXIST')                                         #GB
C 530 FORMAT(I6,T40,'$ 1 IF BDCL EXISTS ')                              #GB
C 540 FORMAT(I6,T40,'$ PRINT PARAMETER ')                               #GB
C 550 FORMAT(I6,T40,'$ METHOD')                                         #GB
C 560 FORMAT(G15.7,T40,'$ EPS')                                         #GB
C 570 FORMAT(G15.7,1X,G15.7,T40,'$ EPS OMEGA ')                         #GB
C 580 FORMAT(I6,T40,'$ FACTORISATION')                                  #GB
C 581 FORMAT(I6,T40,'$ LEVEL OF FACTORISATION')                         #GB
C 590 FORMAT(I6,1X,G15.7,T40,'$ 1 IF COMPRESSION RATIO')                #GB
C
  100 FORMAT(1X,78('*')/' CREATION CONVERSATIONNELLE DES DONNEES '/     #F
     +   ' L''ENCHAINEMENT GRADIENT CONJUGUE (SEQUENTIEL)'/1X,78('*'))  #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. ',A,' ?')                 #F
  125 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. ',A,' ?')                 #F
  130 FORMAT(' -- NOMBRE DE CAS DE CHARGE      (NDSM) ?'/               #F
     +       ' -- TYPE DES VALEURS DU PROBLEME (NTYP) ?')               #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ? ') #F
  215 FORMAT(' -- NOMBRE DE DL PAR NOEUD ?')                            #F
  220 FORMAT(' -- Y A T''IL DES CONDITIONS AUX LIMITES FORCEES ',       #F
     +       '(OUI-NON) ?')                                             #F
  225 FORMAT(' -- Y A T''IL DES RELATIONS LINEAIRES (OUI-NON) ?')       #F
  140 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SOLUTION ?')            #F
  600 FORMAT(' ** CHOIX DE LA METHODE DE RESOLUTION ** ')               #F
  602 FORMAT(' ** LES METHODES POSSIBLES ** '/                          #F
     +   ' METHODE SANS PRECONDITIONNEMENT                        : 0'/ #F
     +   ' PRECONDITIONNEMENT : RELAXATION                        : 1'/ #F
     +   ' PRECONDITIONNEMENT : FACTORISATION INCOMPLETE CHOLESKY : 2'/ #F
     +   ' PRECONDITIONNEMENT : FACTORISATION INCOMPLETE CROUT    : 3'/ #F
     +   ' PRECONDITIONNEMENT : DIAGONAL                          : 4'/ #F
     +   ' PRECONDITIONNEMENT : FACTORISATION INCOMPLETE CHOLESKY '     #F
     +   ,'AVEC REMPLISSAGE : 5'/                                       #F
     +   ' PRECONDITIONNEMENT : FACTORISATION INCOMPLETE CROUT '        #F
     +   ,'AVEC REMPLISSAGE    : 6'/)                                   #F
  605 FORMAT(' -- PARAMETRE D''ARRET DES ITERATIONS   (EPS) (1.E-4) ? ')#F
  606 FORMAT(' -- PARAMETRE DE RELAXATION           (OMEGA) (0<*<2) ? ')#F
  607 FORMAT(' -- COMPRESSER LA MATRICE DE PRECONDITIONNEMENT ',        #F
     +       '(OUI-NON) ?')                                             #F
  610 FORMAT(' -- VALEUR DU RAPPORT DE COMPRESSION  (RAPORT) ?')        #F
  650 FORMAT(' %% REPONSE INCORRECTE ')                                 #F
  660 FORMAT(' ** APPEL DU MODULE : ',A)                                #F
  661 FORMAT(' -- NIVEAU DE FACTORISATION (NIVEAU) ?')                  #F
  500 FORMAT(3I6,T40,'$ NDSM NTYP ND ')                                 #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER '                               #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(I6,T40,'$ 1 SI CL. EN RL. EXISTE ')                        #F
  530 FORMAT(I6,T40,'$ 1 SI BDCL EXISTE ')                              #F
  540 FORMAT(I6,T40,'$ IMPRESSION ')                                    #F
  550 FORMAT(I6,T40,'$ METHODE')                                        #F
  560 FORMAT(G15.7,T40,'$ EPS')                                         #F
  570 FORMAT(G15.7,1X,G15.7,T40,'$ EPS OMEGA ')                         #F
  580 FORMAT(I6,T40,'$ FACTORISATION')                                  #F
  581 FORMAT(I6,T40,'$ NIVEAU DE FACTORISATION')                        #F
  590 FORMAT(I6,1X,G15.7,T40,'$ 1 SI COMPRESSION RAPORT')               #F
C
      END
