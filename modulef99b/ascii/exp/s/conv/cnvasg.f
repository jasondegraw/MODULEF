      SUBROUTINE CNVASG(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE ( PREPGC -->
C  ---    ASSEMBLAGES MORSES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F BAY    INRIA 1984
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
      CALL TRUNIT(NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DES MODULES PREPGC , ASSAMA , ASEMBV
C  ------------------------------------------
      NOMSD = 'AMAT '
    1 WRITE (IMPRIM,135)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         IEAMAM = 1
         WRITE (NFDATA,500) IEAMAM
         WRITE (IMPRIM,125) NOMSD
         CALL LIBCAR(NOMFIC)
         NIAMAM=1
         WRITE (NFDATA,520) NOMFIC,NIAMAM,NOMSD
         WRITE (IMPRIM,126)
         CALL LIBENT(NCODST)
         WRITE (NFDATA,530) NCODST
      ELSE
         IEAMAM = 0
         WRITE (NFDATA,500) IEAMAM
      END IF
    2 WRITE (IMPRIM,140)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      IF ( ITEST ) THEN
         IEAMAK = 1
         WRITE (NFDATA,500) IEAMAK
         WRITE (IMPRIM,125) NOMSD
         CALL LIBCAR(NOMFIC)
         NIAMAK=2
         WRITE (NFDATA,520) NOMFIC,NIAMAK,NOMSD
         WRITE (IMPRIM,126)
         CALL LIBENT(NCODST)
         WRITE (NFDATA,530) NCODST
      ELSE
         IEAMAK = 0
         WRITE (NFDATA,500) IEAMAK
      END IF
C
      IF ( IEAMAM .EQ. 1  .OR.  IEAMAK .EQ. 1 ) THEN
         NOMSD = 'NOPO'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         NINOPO=1
         WRITE (NFDATA,520) NOMFIC,NINOPO,NOMSD
C
         NOMSD = 'MAIL '
         WRITE (IMPRIM,125) NOMSD
         CALL LIBCAR(NOMFIC)
         NIMAIL=1
         WRITE (NFDATA,520) NOMFIC,NIMAIL,NOMSD
C
         NCLRL = 0
    3    WRITE (IMPRIM,160)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 3
         IF ( ITEST ) THEN
            WRITE (IMPRIM,165)
            CALL LIBENT(NCLRL)
            WRITE (NFDATA,500) NCLRL
            NOMSD = 'BDCL'
            WRITE (IMPRIM,125) NOMSD
            CALL LIBCAR(NOMFIC)
            NIBDCL=1
            WRITE (NFDATA,520) NOMFIC,NIBDCL,NOMSD
         ELSE
            WRITE (NFDATA,500) NCLRL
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
         WRITE (NFDATA,500) IEF
         WRITE (IMPRIM,125) NOMSD
         CALL LIBCAR(NOMFIC)
         NIBS=1
         WRITE (NFDATA,520) NOMFIC,NIBS,NOMSD
         WRITE (IMPRIM,130)
         CALL LIBENT(NDSM)
      ELSE
         IEF = 0
         NDSM = 0
         WRITE (NFDATA,500) IEF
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
      WRITE (NFDATA,500) NDSM,NTYP,ND
      IF ( ND .EQ. 0 ) THEN
         NOMSD = 'NDL1'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         NINDL1=1
         WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
      END IF
C
      NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NITAE =1
      WRITE (NFDATA,520) NOMFIC,NITAE,NOMSD
      IF ( IEAMAK .EQ. 1 ) THEN
         WRITE (IMPRIM,150)
         CALL LIBENT(NOT1)
         WRITE (NFDATA,500) NOT1
      END IF
      IF ( IEF .EQ. 1 ) THEN
         WRITE (IMPRIM,155)
         CALL LIBENT(NOT2)
         WRITE (NFDATA,500) NOT2
      END IF
C
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL CREATION OF THE ASSEMBLY DATA', #GB
C    + /,79('*'),/)                                                     #GB
C 110 FORMAT(' --  NAME OF DATA FILE TO CREATE ?')                      #GB
C 120 FORMAT(' --  FILE NAME  OF THE INPUT D.S. ',A,' ?')               #GB
C 125 FORMAT(' --  FILE NAME  OF THE OUTPUT D.S. ',A,' ?')              #GB
C 126 FORMAT(' --  MATRIX STORAGE                          (NCODST) ?'/ #GB
C    +       '    **  0 DIAGONAL , 1 SYMMETRIC , -1 NON-SYMMETRIC ')    #GB
C 130 FORMAT(' --  NUMBER OF LOAD CASES                      (NDSM) ?') #GB
C 131 FORMAT(' --  TYPE OF VALUES OF THE PROBLEM             (NTYP) ?') #GB
C 135 FORMAT(' --  SAVE THE MASS MATRIX                    (YES-NO) ? ')#GB
C 140 FORMAT(' --  SAVE THE STIFFNESS MATRIX          (OUI-NON) ? ')    #GB
C 145 FORMAT(' --  SAUVER LE(S) SECOND(S) MEMBRE(S)    (YES-NO) ? ')    #GB
C 150 FORMAT(' --  NUMBER OF THE ELEMENT STIFFFNESS TABLE ? ')          #GB
C 155 FORMAT(' --  NUMBER OF THE ELEMENT RHS VECTOR ? ')                #GB
C 160 FORMAT(' --  ARE THERE ANY BOUNDARY CONDITIONS I.T.O. ',          #GB
C    +'LINEAR RELATIONSHIPS (YES-NO) ? ')                               #GB
C 165 FORMAT(' --  NUMBER OF THESE CONDITIONS               (NCLRL) ? ')#GB
C 210 FORMAT(' --  NUMBER OF D.O.F. PER NODE IS CONSTANT   (YES-NO) ? ')#GB
C 215 FORMAT(' --  NUMBER OF DEGREES OF FREEDOM PER NODE       (ND) ? ')#GB
C 500 FORMAT(12I6)                                                      #GB
C 510 FORMAT(12(1X,A4))                                                 #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME '                                    #GB
C    +       /,I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 530 FORMAT(I6,T41,'$ NCODST')                                         #GB
C 550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DES',   #F
     +' ASSEMBLAGES ',/,79('*'),/)                                      #F
  110 FORMAT(' --  NOM DU FICHIER DE DONNEES A CREER ?')                #F
  120 FORMAT(' --  NOM DU FICHIER DE LA S.D.E. ',A,' ?')                #F
  125 FORMAT(' --  NOM DU FICHIER DE LA S.D.S. ',A,' ?')                #F
  126 FORMAT(' -- STOCKAGE DE LA MATRICE     (NCODST) ?'/               #F
     +       '    **  0 DIAGONALE , 1 SYMETRIQUE , -1 NON SYMETRIQUE ') #F
  130 FORMAT(' --  NOMBRE DE CAS DE CHARGE                   (NDSM) ?') #F
  131 FORMAT(' --  TYPE DES VALEURS DU PROBLEME              (NTYP) ?') #F
  135 FORMAT(' --  SAUVER LA MATRICE DE MASSE             (OUI-NON) ? ')#F
  140 FORMAT(' --  SAUVER LA MATRICE DE RIGIDITE          (OUI-NON) ? ')#F
  145 FORMAT(' --  SAUVER LE(S) SECOND(S) MEMBRE(S)       (OUI-NON) ? ')#F
  150 FORMAT(' --  NUMERO DU TABLEAU ELEMENTAIRE DE LA RIGIDITE   ? ')  #F
  155 FORMAT(' --  NUMERO DU TABLEAU ELEMENTAIRE DU SECOND MEMBRE ? ')  #F
  160 FORMAT(' --  Y A T''IL DES CONDITIONS LIMITES EN RELATION ',      #F
     +'LINEAIRE (OUI-NON) ? ')                                          #F
  165 FORMAT(' --  NOMBRE DE TELLES CONDITIONS              (NCLRL) ? ')#F
  210 FORMAT(' --  LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ? ')#F
  215 FORMAT(' --  NOMBRE DE DL PAR NOEUD                      (ND) ? ')#F
  500 FORMAT(12I6)                                                      #F
  510 FORMAT(12(1X,A4))                                                 #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER '                               #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  530 FORMAT(I6,T41,'$ NCODST')                                         #F
  550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #F
C
      END
