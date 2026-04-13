      SUBROUTINE CNVDGC(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE ( PREPGC -->
C  ---     GRADIENT CONJUGUE N.S. FICHIER SEQUENTIEL ET M.C. )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :P JOLY 
C  ...................................................................
      CHARACTER*72 NOMFIC,OUINON*4,NOMSD*4
      LOGICAL ITEST,ISORT
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DES MODULES PREPGC , ASSAMA , ASEMBV , CLIMGC , CONDLU,
C                 CCAMAT , DGRADA, IMB
C  ---------------------------------------------------------------
C TEST SUR L EXISTENCE DE AMAT 
 15   WRITE (IMPRIM,135)
      CALL LIBCAR(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 15
      IF ( ITEST ) THEN
      NOMSD = 'AMAT'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NIAMAT = 1
      IEAMAT=1
       WRITE (NFDATA,531) IEAMAT
      WRITE (NFDATA,520) NOMFIC,NIAMAT,NOMSD
                   ELSE
       IEAMAT =0
       WRITE (NFDATA,531) IEAMAT
                  END IF
C
C TEST SUR L EXISTENCE DE B 
 16    WRITE (IMPRIM,136)
      CALL LIBCAR(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 16
      IF ( ITEST ) THEN
      NOMSD = 'B   '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NIBE = 1
      IEBE =1
      WRITE (NFDATA,532) IEBE
      WRITE (NFDATA,520) NOMFIC,NIBE,NOMSD
                   ELSE
      IEBE =0
      WRITE (NFDATA,532) IEBE
      WRITE (IMPRIM,130)
      CALL LECTU1(1,NDSM)
      WRITE (NFDATA,500)NDSM
      END IF 
C
      IF(IEAMAT.NE.0 .AND. IEBE. NE.0) GO TO 20
C  IEAMAT OU IEBE EST NUL
       NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NITAE = 1
      WRITE (NFDATA,520) NOMFIC,NITAE,NOMSD
C
      IF(IEAMAT.NE.0) GOTO20
      NOMSD = 'NOPO'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NINOPO = 1
      WRITE (NFDATA,520) NOMFIC,NINOPO,NOMSD
C
      WRITE (IMPRIM,131)
      CALL LECTU1(1,NTYP)
   17 WRITE (IMPRIM,210)
      CALL LIBCAR(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 17
      IF ( ITEST ) THEN
         WRITE (IMPRIM,215)
         CALL LIBENT(ND)
                   ELSE
         ND = 0
      END IF
      WRITE (NFDATA,500) NTYP,ND
      IF ( ND .EQ. 0 ) THEN
         NOMSD = 'NDL1'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         NINDL1 = 1
         WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
       END IF
C
 20    CONTINUE
   18 WRITE (IMPRIM,220)
      CALL LIBCAR(OUINON)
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
         CALL LIBCAR(OUINON)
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

C
      NOMSD = 'AMAC'
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      NIAMAC = 2
      WRITE (NFDATA,520) NOMFIC,NIAMAC,NOMSD
C
      WRITE (IMPRIM,600)
      CALL LIBENT(NIVEAU)     
      WRITE (NFDATA,560) NIVEAU
      WRITE (IMPRIM,605)
      CALL LIBRSP(SIGMA)
C
      WRITE (NFDATA,570) SIGMA
      IECOMP=0
      WRITE (IMPRIM,607)
      CALL LIBCAR(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      RAPORT = 0.
      IF (ITEST) THEN
           IECOMP=1
           WRITE (IMPRIM,610)
           CALL LIBRSP(RAPORT)
      END IF
      WRITE (NFDATA,590) IECOMP,RAPORT
      WRITE (IMPRIM,606)   
      CALL LIBRSP(EPS)
      WRITE (NFDATA,550) EPS
C
      NOMSD = 'B   '
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      NIBS = 2
      WRITE (NFDATA,520) NOMFIC,NIBS,NOMSD
      WRITE (IMPRIM,140)
      CALL LIBENT(IMPRB)
      WRITE (NFDATA,540) IMPRB
C
      CLOSE(NFDATA)
  100 FORMAT(1X,78('*')/' CREATION CONVERSATIONNELLE DES DONNEES '/     #F
     +   ' L''ENCHAINEMENT GRADIENT CONJUGUE (SEQUENTIEL)'/1X,78('*'))  #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. ',A,' ?')                 #F
  125 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. ',A,' ?')                 #F
  130 FORMAT(' -- NOMBRE DE CAS DE CHARGE      (NDSM) ?')               #F
  131 FORMAT(' -- TYPE DES VALEURS DU PROBLEME (NTYP) ?')               #F
  135 FORMAT('-- LA MATRICE AMAT EXISTE -T- ELLE?')                     #F
  136 FORMAT('-- LA MATRICE BE EXISTE -T- ELLE?')                       #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ? ') #F
  215 FORMAT(' -- NOMBRE DE DL PAR NOEUD ?')                            #F
  220 FORMAT(' -- Y A T''IL DES CONDITIONS AUX LIMITES FORCEES ',       #F
     +       '(OUI-NON) ?')                                             #F
  225 FORMAT(' -- Y A T''IL DES RELATIONS LINEAIRES (OUI-NON) ?')       #F
  140 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SOLUTION ?')            #F
  600 FORMAT(' -- PARAMETRE NIVEAU DE FACTORISATION ?')                 #F
  606 FORMAT(' -- PARAMETRE D''ARRET DES ITERATIONS   (EPS)   ? ')      #F
  605 FORMAT(' -- PARAMETRE DE FACTORISATION          (SIGMA) ? ')      #F
  607 FORMAT(' -- COMPRESSER LA MATRICE DE PRECONDITIONNEMENT ',        #F
     +       '(OUI-NON) ?')                                             #F
  610 FORMAT(' -- VALEUR DU RAPPORT DE COMPRESSION  (RAPORT) ?')        #F
  650 FORMAT(' %% REPONSE INCORRECTE ')                                 #F
  660 FORMAT(' ** APPEL DU MODULE : ',A)                                #F
  500 FORMAT(3I6,T40,'$ NDSM NTYP ND ')                                 #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER '                               #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(I6,T40,'$ 1 SI CL. EN RL. EXISTE ')                        #F
  530 FORMAT(I6,T40,'$ 1 SI BDCL EXISTE ')                              #F
  531  FORMAT(I6,T40,'$ 1 SI AMAT EXISTE ')                             #F
  532  FORMAT(I6,T40,'$ 1 SI BE   EXISTE ')                             #F
  540 FORMAT(I6,T40,'$ IMPRESSION ')                                    #F
  550 FORMAT(G15.7,T40,'$ EPS')                                         #F
  560 FORMAT(I6,T40,'$ NIVEAU ')                                        #F
  570 FORMAT(G15.7,T40,'$ SIGMA ')                                      #F
  580 FORMAT(I6,T40,'$ FACTORISATION')                                  #F
  581 FORMAT(I6,T40,'$ NIVEAU DE FACTORISATION')                        #F
  582 FORMAT(G15.7,T40,'$ FACTEUR DE STABILISATION')                    #F
  590 FORMAT(I6,1X,G15.7,T40,'$ 1 SI COMPRESSION RAPORT')               #F
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR THE'          #GB
C    + ,' GAUSS SEQUENCE (SEQUENTIAL)',/,79('*'),/)                     #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' -- FILE NAME OF THE INPUT D.S. ',A,' ?')                 #GB
C 125 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. ',A,' ?')                #GB
C 130 FORMAT(' -- NUMBER OF LOAD CASES         (NDSM) ?')               #GB
C 131 FORMAT(' -- TYPE OF VALUES OF THE PROBLEM (NTYP) ?')              #GB
C 135 FORMAT('-- IST   AMAT EXISTING?')                                 #GB
C 136 FORMAT('-- IST BE EXISTING?')                                     #GB
C 210 FORMAT(' -- NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO)'       #GB
C    +,' ?')                                                            #GB
C 215 FORMAT(' -- NUMBER OF DEGREES OF FREEDOM PER NODE ?')             #GB
C 220 FORMAT(' -- ARE THERE IMPOSED BOUNDARY CONDITIONS (YES-NO) ?')    #GB
C 225 FORMAT(' -- ARE THERE LINEAR RELATIONS (YES-NO) ?')               #GB
C 140 FORMAT(' -- PRINT PARAMETER FOR THE SOLUTION ?')                  #GB
C 600 FORMAT(' -- FACTORISATION LEVEL ?')                               #GB
C 606 FORMAT(' -- TERMINATION PARAMETER OF THE ITERATIONS   (EPS)   ? ')#GB
C 605 FORMAT(' -- FACTORISATION PARAMETER          (SIGMA) ? ')         #GB
C 607 FORMAT(' -- COMPRESS MATRICE  PRECONDITIONNING MATRICE ',         #GB
C    +       '(OUI-NON) ?')                                             #GB
C 610 FORMAT(' -- COMPRESSION RATIO  (RAPORT) ?')                       #GB
C 650 FORMAT(' %% ERROR CNVDGC: WRONG RESPONSE - TRY AGAIN')            #GB
C 660 FORMAT(' ** CALL MODULE : ',A)                                    #GB
C 500 FORMAT(3I6,T40,'$ NDSM  NTYP  ND')                                #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME'                                     #GB
C    +        /I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 525 FORMAT(I6,T40,'$ 1 IF BOUNDARY CONDITIONS I.T.O. LINEAR '         #GB
C    +  ,'RELATIONS EXIST ')                                            #GB
C 530 FORMAT(I6,T40,'$ 1 IF BDCL EXISTS ')                              #GB
C 531 FORMAT(I6,T40,'$ 1 IF AMAT EXISTS ')                              #GB
C 532 FORMAT(I6,T40,'$ 1 IF B    EXISTS ')                              #GB
C 540 FORMAT(I6,T40,'$ PRINT PARAMETER ')                               #GB
C 550 FORMAT(G15.7,T40,'$ EPS')                                         #GB
C 560 FORMAT(I6,T40,'$ LEVEL ')                                         #GB
C 570 FORMAT(G15.7,1X,G15.7,T40,'$ SIGMA EPS ')                         #GB
C 580 FORMAT(I6,T40,'$ FACTORISATION')                                  #GB
C 581 FORMAT(I6,T40,'$  FACTORISATION LEVEL ')                          #GB
C 582 FORMAT(G15.7,T40,'$ FACTOR OF STABILISATION')                     #GB
C 590 FORMAT(I6,1X,G15.7,T40,'$ 1 IF COMPRESSION RAPORT')               #GB
      END

