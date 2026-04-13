      SUBROUTINE CNVFRO(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  PROGRAMME CNVFRO  ( AAFRONT )
C                  ----------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE ( PREPAF -->
C  ---     METHODE FRONTALE  FICHIER SEQUENTIEL ET M.S. )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F BAY     INRIA 1984
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,MI(1020)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE
     +             ,IMPLEC,INILEC,FILLER
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOMSD*4,NOMMOD*6
      LOGICAL ITEST,ISORT
C
      WRITE (IMPRIM,100)
      WRITE (IMPRIM,101)
      WRITE (IMPRIM,102)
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
C  APPEL DES MODULES PREPAF , FRONT
C ---------------------------------------------------------------------
C
      NOMSD = 'MAIL'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIMAIL)
      WRITE (NFDATA,520) NOMFIC,NIMAIL,NOMSD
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
         WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
      END IF
C
      NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NITAE )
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
         CALL LIBENT(NIBDCL)
         WRITE (NFDATA,525) IEBDCL
         WRITE (NFDATA,520) NOMFIC,NIBDCL,NOMSD
                   ELSE
         IEBDCL = 0
         WRITE (NFDATA,525) IEBDCL
      END IF
C
      NOMSD = 'B   '
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIBS)
      WRITE (NFDATA,520) NOMFIC,NIBS,NOMSD
      WRITE (IMPRIM,140)
      CALL LIBENT(IMPRB)
      WRITE (NFDATA,515) IMPRB
      WRITE (IMPRIM,170)
      CALL LIBENT(NF)
      WRITE (NFDATA,540) NF
C
   90 CONTINUE
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION OF THE ')         #GB
C 101 FORMAT(' FRONTAL METHOD SEQUENCE (SEQUENTIAL)')                   #GB
C 102 FORMAT(79('*'))                                                   #GB
C 110 FORMAT(4X,'-- NAME OF DATA FILE TO CREATE ?')                     #GB
C 120 FORMAT(4X,'-- NAME AND LEVEL OF THE INPUT D.S. ',A,' ?')          #GB
C 125 FORMAT(4X,'-- NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?')         #GB
C 130 FORMAT(4X,'-- NUMBER OF LOAD CASES          (NDSM) ?',/,          #GB
C    +       4X,'-- TYPE OF VALUES OF THE PROBLEM (NTYP) ?')            #GB
C 170 FORMAT(4X,'-- VALUE OF THE INCREASE OF THE NUMBER OF FRONTS ? ')  #GB
C 210 FORMAT(4X,'-- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO)' #GB
C    +,' ?')                                                            #GB
C 215 FORMAT(4X,'-- NUMBER OF D.O.F. PER NODE ?')                       #GB
C 220 FORMAT(4X,'-- ARE THERE IMPOSED BOUNDARY CONDITIONS (YES-NO) ?')  #GB
C 140 FORMAT(4X,'-- PRINT PARAMETER OF THE SOLUTION ?')                 #GB
C 500 FORMAT(3I6,T40,'$ NDSM  NTYP  ND')                                #GB
C 515 FORMAT(I6,T40,'$ IMPREB')                                         #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME'                                     #GB
C    +        /I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 525 FORMAT(I6,T40,'$ 1 IF BOUNDARY CONDITIONS I.T.O. LINEAR '         #GB
C    +  ,'RELATIONS EXIST ')                                            #GB
C 540 FORMAT(1X,I6,T40,'$ INCREASE OF THE NUMBER OF FRONTS')            #GB
C 550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE ')   #F
  101 FORMAT(' L''ENCHAINEMENT METHODE FRONTALE (SEQUENTIEL)')          #F
  102 FORMAT(79('*'))                                                   #F
  110 FORMAT(4X,'-- NOM DU FICHIER DE DONNEES A CREER ?')               #F
  120 FORMAT(4X,'-- NOM ET NIVEAU DE LA S.D.E. ',A,' ?')                #F
  125 FORMAT(4X,'-- NOM ET NIVEAU DE LA S.D.S. ',A,' ?')                #F
  130 FORMAT(4X,'-- NOMBRE DE CAS DE CHARGE      (NDSM) ?',/,           #F
     +       4X,'-- TYPE DES VALEURS DU PROBLEME (NTYP) ?')             #F
  170 FORMAT(4X,'-- VALEUR DU MAJORANT DU NOMBRE DE FRONTS ? ')         #F
  210 FORMAT(4X,'-- LE NOMBRE DE DL PAR NOEUD EST IL CONSTANT (OUI-NON)'#F
     +,' ?')                                                            #F
  215 FORMAT(4X,'-- NOMBRE DE DL PAR NOEUD ?')                          #F
  220 FORMAT(4X,'-- Y A T''IL DES CONDITIONS AUX LIMITES FORCEES (OUI-NO#F
     +N) ?')                                                            #F
  140 FORMAT(4X,'-- PARAMETRE D''IMPRESSION DE LA SOLUTION ?')          #F
  500 FORMAT(3I6,T40,'$ NDSM  NTYP  ND')                                #F
  515 FORMAT(I6,T40,'$ IMPREB')                                         #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +        /I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(I6,T40,'$ 1 SI CL. EN RL. EXISTE ')                        #F
  540 FORMAT(1X,I6,T40,'$ MAJORANT DU NOMBRE DE FRONTS')                #F
  550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #F
C
      END
