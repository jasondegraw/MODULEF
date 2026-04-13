      SUBROUTINE CNVCHR(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE (  CLIMPC
C  ---       ET CHOLPC (EVENTUELEMENT) A PARTITR DE SECOND MEMBRE ET
C            RIGIDITE ASSEMBLES (S.D. B ET MUA) OU DIRECTEMENT DE LA
C          RESOLUTION CHOLESKY AVEC FICHIER SEQUENTIEL ET M.C.
C          PROGRAMME CHORXX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1986, B. ROUSSELET NICE ET INRIA
C  ...................................................................
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOMSD*4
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
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DES MODULES  CLIMPC , CHOLPC ,
C  ----------------- DRCHPC ET IMB
C
C
      WRITE (IMPRIM,130)
      CALL LIBENT(NDSM)
      CALL LIBENT(NTYP)
C
   17 WRITE (IMPRIM,210)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 17
C
      IF ( ITEST ) THEN
         WRITE (IMPRIM,215)
         CALL LIBENT(ND)
                   ELSE
         ND = 0
      END IF
C
      WRITE (NFDATA,500) NDSM,NTYP,ND
C
      IF ( ND .EQ. 0 ) THEN
         NOMSD = 'NDL1'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINDL1)
         WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
      END IF
C
C
   18 WRITE (IMPRIM,220)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 18
C
      NOMSD = 'BDCL'
C
      IF ( ITEST ) THEN
         IEBDCL = 1
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBDCL)
         WRITE (NFDATA,505) IEBDCL,NOMSD
         WRITE (NFDATA,520) NOMFIC,NIBDCL,NOMSD
C
   19    WRITE (IMPRIM,225)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 19
C
         NCLRL = 0
         IF (ITEST) NCLRL = 1
         WRITE(NFDATA,525) NCLRL
C
                   ELSE
         IEBDCL = 0
         WRITE (NFDATA,505) IEBDCL,NOMSD
      END IF
C
      NOMSD='MUAI'
C
   29 WRITE (IMPRIM,240)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 29
C
      IF (ITEST) THEN
         IETRIA = 1
         WRITE (NFDATA,505) IETRIA,NOMSD
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIMUA)
         WRITE(NFDATA,520) NOMFIC,NIMUA,NOMSD
                 ELSE
         IETRIA = 0
         WRITE(NFDATA,505) IETRIA,NOMSD
      END IF
C
      NOMSD = 'MUAT'
      IF (IETRIA .EQ. 1) THEN
         WRITE (IMPRIM,125) NOMSD
                         ELSE
         WRITE (IMPRIM,120) NOMSD
      ENDIF
C
      CALL LIBCAR (NOMFIC)
      CALL LIBENT (NIMUAT)
      WRITE (NFDATA,520) NOMFIC,NIMUAT,NOMSD
      NOMSD = 'B   '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIBE)
      WRITE (NFDATA,520) NOMFIC,NIBE,NOMSD
      WRITE (IMPRIM,140)
      CALL LIBENT(IMPRB)
      WRITE (NFDATA,515) IMPRB
C
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR THE           #GB
C    +  INCORPORATION  OF BOUNDARY CONDITIONS, CHOLESKY TRIANGULATION   #GB
C    +  AND SOLUTION BY FORWARD-BACK-SUBSTITUTION  SEQUENCE             #GB
C    +  (SEQUENTIAL)',/,79('*'),/)                                      #GB
C 101 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION                   #GB
C    +FOR THE CHOLESKY SEQUENCE (DIRECT ACCESS)',/,79('*'),/)           #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?')       #GB
C 125 FORMAT(' -- FILE NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?')      #GB
C 130 FORMAT(' -- NUMBER OF LOAD CASES      (NDSM) ?',/,                #GB
C    +       '    TYPE OF VALUES OF THE PROBLEM (NTYP) ?')              #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO)'   #GB
C    +,' ?')                                                            #GB
C 215 FORMAT(' -- NUMBER OF D.O.F. PER NODE ?')                         #GB
C 220 FORMAT(' -- THERE ARE IMPOSED BOUNDARY CONDITIONS (YES-NO) ?')    #GB
C 225 FORMAT(' -- THERE ARE LINEAR RELATIONS (YES-NO) ?')               #GB
C 240 FORMAT(' -- INCORPORATE IMPOSED BOUNDARY CONDITIONS ',            #GB
C    +'(CLIMPC) AND TRIANGULATE STIFFNESS MATRIX WITH CHOLPC'/          #GB
C    +'(IF NOT INCORPORATE B.C.S IN B ONLY)',                           #GB
C    +'(YES-NO) ?')                                                     #GB
C 140 FORMAT(' -- PRINT PARAMETER OF THE SOLUTION ?')                   #GB
C 500 FORMAT(3I6,T40,'$ NDSM  NTYP  ND')                                #GB
C 505 FORMAT(I6,T40,'$ 1 IF ',A,' IS USED , 0 IF NOT')                  #GB
C 515 FORMAT(I6,T40,'$ IMPREB')                                         #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME'                                     #GB
C    +        /I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 525 FORMAT(I6,T40,'$ 1 IF BOUNDARY CONDITIONS I.T.O. LINEAR RELATIONS'#GB
C    + ,' EXIST ')                                                      #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE L''EN#F
     +  CHAINEMENT TRAITEMENT DES CONDITIONS AUX LIMITES, TRIANGULATION #F
     +   DE CHOLESKY ET RESOLUTION PAR DESCENTE REMONTEE                #F
     +  (SEQUENTIEL)',/,79('*'),/)                                      #F
  101 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE L''EN#F
     +CHAINEMENT CHOLESKY (ACCES DIRECT)',/,79('*'),/)                  #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?')       #F
  125 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. ',A,' ?')       #F
  130 FORMAT(' -- NOMBRE DE CAS DE CHARGE      (NDSM) ?',/,             #F
     +       '    TYPE DES VALEURS DU PROBLEME (NTYP) ?')               #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST IL CONSTANT (OUI-NON)'  #F
     +,' ?')                                                            #F
  215 FORMAT(' -- NOMBRE DE DL PAR NOEUD ?')                            #F
  220 FORMAT(' -- Y A T''IL DES CONDITIONS AUX LIMITES FORCEES (OUI-',  #F
     +'NON) ?')                                                         #F
  225 FORMAT(' -- Y A T''IL DES RELATIONS LINEAIRES (OUI-NON) ?')       #F
  240 FORMAT(' --  PRENDRE EN COMPTE DES CONDITIONS AUX LIMITES ',      #F
     +'FORCEES (CLIMPC) ET TRIANGUL. LA MATR.DE RIGIDITE AVEC CHOLPC'/  #F
     +'(SINON PRISE EN COMPTE DES C.L. SUR B SEULEMENT)',               #F
     +'(OUI - NON) ?')                                                  #F
  140 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SOLUTION ?')            #F
  500 FORMAT(3I6,T40,'$ NDSM  NTYP  ND')                                #F
  505 FORMAT(I6,T40,'$ 1 SI ',A,' EST UTILISE , 0 SINON')               #F
  515 FORMAT(I6,T40,'$ IMPREB')                                         #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +        /I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(I6,T40,'$ 1 SI CL. EN RL. EXISTE ')                        #F
C
      END
