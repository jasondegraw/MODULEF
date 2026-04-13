      SUBROUTINE CNVCRO(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE ( PREPAC -->
C  ---     RESOLUTION CROUT AVEC FICHIER SEQUENTIEL ET M.C. )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F BAY   INRIA 1984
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
C  APPEL DES MODULES PREPAC , ASSMUA , ASEMBV , CLIMPC , CHOLPC ,
C  ----------------- DRCHPC ET IMB
C
      NOMSD = 'MAIL'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIMAIL)
      WRITE (NFDATA,520) NOMFIC,NIMAIL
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
         CALL LIBENT(NINDL1)
         WRITE (NFDATA,520) NOMFIC,NINDL1
      END IF
C
      NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NITAE )
      WRITE (NFDATA,520) NOMFIC,NITAE
C
   18 WRITE (IMPRIM,220)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 18
      NOMSD = 'BDCL'
      IF ( ITEST ) THEN
         IEBDCL = 1
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBDCL)
         WRITE (NFDATA,505) IEBDCL,NOMSD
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
         WRITE (NFDATA,505) IEBDCL,NOMSD
      END IF
C
      NOMSD = 'B   '
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIBS)
      WRITE (NFDATA,520) NOMFIC,NIBS
      WRITE (IMPRIM,140)
      CALL LIBENT(IMPRB)
      WRITE (NFDATA,515) IMPRB
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR THE'          #GB
C    + ,' CROUT SEQUENCE (SEQUENTIAL)',/,79('*'),/)                     #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' -- FILE NAME AND LEVEL OF INPUT D.S. ',A,' ?')           #GB
C 125 FORMAT(' -- FILE NAME AND LEVEL OF OUTPUT D.S. ',A,' ?')          #GB
C 130 FORMAT(' -- NUMBER OF LOAD CASES           (NDSM) ?',/,           #GB
C    +       '    TYPE DOF VALUES OF THE PROBLEM (NTYP) ?')             #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO) ?')#GB
C 215 FORMAT(' -- NUMBER OF D.O.F. PER NODE ?')                         #GB
C 220 FORMAT(' -- ARE THERE IMPOSED BOUNDARY CONDITIONS ',              #GB
C    +       '(YES-NO) ?')                                              #GB
C 225 FORMAT(' -- ARE THERE LINEAR RELATIONS (YES-NO) ?')               #GB
C 140 FORMAT(' -- PRINT PARAMETER OF THE SOLUTION ?')                   #GB
C 500 FORMAT(3I6,T40,'$ NDSM  NTYP  ND')                                #GB
C 505 FORMAT(I6,T40,'$ 1 IF ',A,' IS USED , 0 IF NOT')                  #GB
C 515 FORMAT(I6,T40,'$ IMPREB')                                         #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME',I6,/,                               #GB
C    +        I6,T40,'$     AND LEVEL OF THE D.S. ',A)                  #GB
C 525 FORMAT(I6,T40,'$ 1 IF B.C. EXIST AS L.R ')                        #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE L''EN#F
     +CHAINEMENT CROUT (SEQUENTIEL)',/,79('*'),/)                       #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?')       #F
  125 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. ',A,' ?')       #F
  130 FORMAT(' -- NOMBRE DE CAS DE CHARGE      (NDSM) ?',/,             #F
     +       '    TYPE DES VALEURS DU PROBLEME (NTYP) ?')               #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ?')  #F
  215 FORMAT(' -- NOMBRE DE DL PAR NOEUD ?')                            #F
  220 FORMAT(' -- Y A T''IL DES CONDITIONS AUX LIMITES FORCEES ',       #F
     +       '(OUI-NON) ?')                                             #F
  225 FORMAT(' -- Y A T''IL DES RELATIONS LINEAIRES (OUI-NON) ?')       #F
  140 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SOLUTION ?')            #F
  500 FORMAT(3I6,T40,'$ NDSM  NTYP  ND')                                #F
  505 FORMAT(I6,T40,'$ 1 SI ',A,' EST UTILISE , 0 SINON')               #F
  515 FORMAT(I6,T40,'$ IMPREB')                                         #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +        /I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(I6,T40,'$ 1 SI CL. EN RL. EXISTE ')                        #F
C
      END
