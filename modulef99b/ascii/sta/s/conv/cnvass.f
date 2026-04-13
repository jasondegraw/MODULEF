      SUBROUTINE CNVASS(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE ( PREPAC -->
C  ---    ASSEMBLAGES PROFILS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1984
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE
     +             ,IMPLEC,INILEC,FILLER
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOMSD*4
      LOGICAL ITEST,ISORT
C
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
C  APPEL DES MODULES PREPAC , ASSMUA , ASEMBV
C  ------------------------------------------
      NOMSD = 'MUA '
    1 WRITE (IMPRIM,135)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         IEMUAM = 1
         WRITE (NFDATA,500) IEMUAM
         WRITE (IMPRIM,125) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIMUAM)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIMUAM
         WRITE (IMPRIM,126)
         CALL LIBENT(NCODST)
         WRITE (NFDATA,530) NCODST
      ELSE
         IEMUAM = 0
         WRITE (NFDATA,500) IEMUAM
      END IF
    2 WRITE (IMPRIM,140)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      IF ( ITEST ) THEN
         IEMUAK = 1
         WRITE (NFDATA,501) IEMUAK
         WRITE (IMPRIM,125) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIMUAK)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIMUAK
         WRITE (IMPRIM,126)
         CALL LIBENT(NCODST)
         WRITE (NFDATA,530) NCODST
      ELSE
         IEMUAK = 0
         WRITE (NFDATA,501) IEMUAK
      END IF
C
      IF ( IEMUAM .EQ. 1  .OR.  IEMUAK .EQ. 1 ) THEN
         NOMSD = 'MAIL '
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIMAIL)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIMAIL
C
         NCLRL = 0
    3    WRITE (IMPRIM,160)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 3
         IF ( ITEST ) THEN
            WRITE (IMPRIM,165)
            CALL LIBENT(NCLRL)
            WRITE (NFDATA,510) NCLRL
            NOMSD = 'BDCL'
            WRITE (IMPRIM,125) NOMSD
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NIBDCL)
            WRITE (NFDATA,520) NOMFIC,NOMSD,NIBDCL
         ELSE
            WRITE (NFDATA,510) NCLRL
         END IF
      END IF
C
      NOMSD = 'B   '
    4 WRITE (IMPRIM,145)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 4
      IF ( ITEST ) THEN
         IEF = 1
         WRITE (NFDATA,502) IEF
         WRITE (IMPRIM,125) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBS)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIBS
         WRITE (IMPRIM,130)
         CALL LIBENT(NDSM)
      ELSE
         IEF = 0
         WRITE (NFDATA,500) IEF
         NDSM = 0
      END IF
      WRITE (IMPRIM,131)
      CALL LIBENT(NTYP)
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
      WRITE (NFDATA,540) NDSM,NTYP,ND
      IF ( ND .EQ. 0 ) THEN
         NOMSD = 'NDL1'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINDL1)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NINDL1
      END IF
C
      NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NITAE )
      WRITE (NFDATA,520) NOMFIC,NOMSD,NITAE
C
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL CREATION OF THE',               #GB
C    +' ASSEMBLY DATA ',/,79('*'),/)                                    #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?')       #GB
C 125 FORMAT(' -- FILE NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?')      #GB
C 126 FORMAT(' -- MATRIX STORAGE             (NCODST) ?'/               #GB
C    +'    **  0 DIAGONAL , 1 SYMMETRIC , -1 NON-SYMMETRIC ')           #GB
C 130 FORMAT(' -- NUMBER OF LOAD CASES        (NDSM) ?')                #GB
C 131 FORMAT(' -- TYPE OF VALUES OF THE PROBLEM (NTYP) ?'/              #GB
C    +       '    **  2 REEL SIMPLE , 5 REEL DOUBLE ')                  #GB
C 135 FORMAT(' -- SAVE THE MASS MATRIX      (YES-NO) ?')                #GB
C 140 FORMAT(' -- SAVE THE STIFFNESS MATRIX (YES-NO) ?')                #GB
C 145 FORMAT(' -- SAVE THE RHS VECTOR       (YES-NO) ?')                #GB
C 160 FORMAT(' -- ARE THERE ANY BOUNDARY CONDITIONS I.T.O. ',           #GB
C    +'LINEAR RELATIONS (YES-NO) ? ')                                   #GB
C 165 FORMAT(' -- NUMBER OF THESE CONDITIONS ? ')                       #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO)'   #GB
C    +,' ?')                                                            #GB
C 215 FORMAT(' -- NUMBER OF DEGREES OF FREEDOM PER NODE ?')             #GB
C 500 FORMAT(I6,T41,'$ 1 IF MASS EXISTS')                               #GB
C 501 FORMAT(I6,T41,'$ 1 IF STIFFNESS EXISTS')                          #GB
C 502 FORMAT(I6,T41,'$ 1 IF RHS VECTOR EXISTS')                         #GB
C 510 FORMAT(I6,T41,'$ NCLRL')                                          #GB
C 520 FORMAT(1X,A,T41,'$ NAME OF FILE CONTAINING ',A/I6,T41,            #GB
C    +      '$ AND LEVEL')                                              #GB
C 530 FORMAT(I6,T41,'$ NCODST')                                         #GB
C 540 FORMAT(3I6,T41,'$ NDSM NTYP ND')                                  #GB
C 550 FORMAT(I6,T41,'$ NOT POUR ',A)                                    #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DES',   #F
     +' ASSEMBLAGES ',/,79('*'),/)                                      #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?')       #F
  125 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. ',A,' ?')       #F
  126 FORMAT(' -- STOCKAGE DE LA MATRICE     (NCODST) ?'/               #F
     +       '    **  0 DIAGONALE , 1 SYMETRIQUE , -1 NON SYMETRIQUE ') #F
  130 FORMAT(' -- NOMBRE DE CAS DE CHARGE      (NDSM) ?')               #F
  131 FORMAT(' -- TYPE DES VALEURS DU PROBLEME (NTYP) ?'/               #F
     +       '    **  2 REEL SIMPLE , 5 REEL DOUBLE ')                  #F
  135 FORMAT(' -- SAUVER LA MATRICE DE MASSE (OUI-NON) ?')              #F
  140 FORMAT(' -- SAUVER LA MATRICE DE RIGIDITE (OUI-NON) ?')           #F
  145 FORMAT(' -- SAUVER LE SECOND MEMBRE (OUI-NON) ?')                 #F
  160 FORMAT(' -- Y A T''IL DES CONDITIONS LIMITES EN RELATION ',       #F
     +'LINEAIRE (OUI-NON) ? ')                                          #F
  165 FORMAT(' -- NOMBRE DE TELLES CONDITIONS ? ')                      #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST IL CONSTANT (OUI-NON)'  #F
     +,' ?')                                                            #F
  215 FORMAT(' -- NOMBRE DE DL PAR NOEUD ?')                            #F
  500 FORMAT(I6,T41,'$ 1 SI MASSE EXISTE')                              #F
  501 FORMAT(I6,T41,'$ 1 SI RIGIDITE EXISTE')                           #F
  502 FORMAT(I6,T41,'$ 1 SI SECOND MEMBRE EXISTE')                      #F
  510 FORMAT(I6,T41,'$ NCLRL')                                          #F
  520 FORMAT(1X,A,T41,'$ NOM DU FICHIER CONTENANT ',A/I6,T41,           #F
     +      '$ ET NIVEAU')                                              #F
  530 FORMAT(I6,T41,'$ NCODST')                                         #F
  540 FORMAT(3I6,T41,'$ NDSM NTYP ND')                                  #F
  550 FORMAT(I6,T41,'$ NOT POUR ',A)                                    #F
C
      END
