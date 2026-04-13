      SUBROUTINE CNVEVM(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE EVOLMP
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1984
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOMSD*4,TEMPS*60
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
C  APPEL DU MODULE EVOLMP
C  ----------------------
      WRITE (IMPRIM,111)
      CALL LIBENT(MINIT)
      WRITE (NFDATA,550) MINIT
      NOMSD = 'MUA '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NIMUAM = 0
      WRITE (NFDATA,520) NOMFIC,NIMUAM
      IF ( MINIT .GE. 2 ) THEN
         WRITE (IMPRIM,121)
         CALL LIBRSP(CM)
         WRITE (NFDATA,540) CM
      END IF
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      NIMUAK = 1
      WRITE (NFDATA,520) NOMFIC,NIMUAK
      IF ( MINIT .GE. 2 ) THEN
         WRITE (IMPRIM,126)
         CALL LIBRSP(CK)
         WRITE (NFDATA,540) CK
      END IF
C
      NOMSD = 'B   '
      WRITE (IMPRIM,130) NOMSD
      CALL LIBCAR(NOMFIC)
      NIB0 = 35
      WRITE (NFDATA,520) NOMFIC,NIB0
      WRITE (IMPRIM,135) NOMSD
      CALL LIBCAR(NOMFIC)
      NIBF = 34
      WRITE (NFDATA,520) NOMFIC,NIBF
C
      IETEMP = 0
      WRITE (IMPRIM,165)
    1 WRITE (IMPRIM,180)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         IETEMP = 1
         WRITE (NFDATA,500) IETEMP
         WRITE (IMPRIM,175)
         CALL LIBMAJ(TEMPS)
         WRITE (NFDATA,530) TEMPS
      ELSE
         WRITE (NFDATA,500) IETEMP
         WRITE (IMPRIM,185)
      END IF
C
    2 WRITE (IMPRIM,210)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      IF ( ITEST ) THEN
         ND = 100
         WRITE (NFDATA,500) ND
      ELSE
         ND = 0
         WRITE (NFDATA,500) ND
         NOMSD = 'NDL1'
         WRITE (IMPRIM,140) NOMSD
         CALL LIBCAR(NOMFIC)
         NINDL1 = 0
         WRITE (NFDATA,520) NOMFIC,NINDL1
      END IF
C
    3 WRITE (IMPRIM,220)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 3
      IF ( ITEST ) THEN
         IEBDCL = 1
         NOMSD = 'BDCL'
         WRITE (IMPRIM,122) NOMSD
         CALL LIBCAR(NOMFIC)
         NIBDCL = 0
         WRITE (NFDATA,500) IEBDCL
         WRITE (NFDATA,520) NOMFIC,NIBDCL
                   ELSE
         IEBDCL = 0
         WRITE (NFDATA,500) IEBDCL
      END IF
C
      NOMSD = 'B   '
      WRITE (IMPRIM,145) NOMSD,NIB0,NIBF
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIBS)
      WRITE (NFDATA,520) NOMFIC,NIBS
C
    4 WRITE (IMPRIM,150)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 4
      IF ( ITEST ) THEN
         NFBA = 50
         WRITE (IMPRIM,155)
         CALL LIBCAR(NOMFIC)
         WRITE (NFDATA,500) NFBA
         WRITE (NFDATA,520) NOMFIC,NFBA
      ELSE
         NFBA = 0
         WRITE (NFDATA,500) NFBA
      END IF
      WRITE (IMPRIM,160)
      CALL LECTU3(2,T0,TMAX,DELTAT)
      WRITE (NFDATA,540) T0,TMAX,DELTAT
      WRITE (IMPRIM,161)
      CALL LIBENT(NQ)
      WRITE (NFDATA,500) NQ
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR THE',         #GB
C    +' TRANSIENT SOLUTION ',/,79('*'),/)                               #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 111 FORMAT(' -- TYPE OF PROBLEM : ORDER 1 : 0 , ORDER 2 : 2 ? ')      #GB
C 120 FORMAT(' -- NAME OF FILE CONTAINING THE MASS MATRIX ( ',A,' ) ?') #GB
C 122 FORMAT(' -- NAME OF FILE CONTAINING THE IMPOSED CONDITIONS ',     #GB
C    +       ' ( ',A,' ) ?')                                            #GB
C 121 FORMAT(' -- MASS COMPONENT OF THE DAMPING ? ')                    #GB
C 125 FORMAT(' -- NAME OF FILE CONTAINING THE STIFFNESS MATRIX '        #GB
C    +       ,' ( ',A,' ) ?')                                           #GB
C 126 FORMAT(' -- STIFFNESS COMPONENT OF THE DAMPING ? ')               #GB
C 130 FORMAT(' -- NAME OF FILE CONTAINING THEN INITIAL SOLUTION ',      #GB
C    +       ' ( ',A,' ) ?')                                            #GB
C 135 FORMAT(' -- NAME OF FILE CONTAINING THE CONSTANT PART OF THE ',   #GB
C    +       ' RHS VECTOR ( ',A,')  ?')                                 #GB
C 140 FORMAT(' -- NAME OF FILE CONTAINING THE NODAL POINTERS ',         #GB
C    +       '(',A,' ) ?')                                              #GB
C 145 FORMAT(' -- FILE NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?'/      #GB
C    +       ' ** LEVEL DIFFERENT TO ',I6,' AND ',I6)                   #GB
C 150 FORMAT(' -- SAVE THE SOLUTION FOR THE ENTIRE TIME DURATION',      #GB
C    +       ' (YES-NO) ?')                                             #GB
C 155 FORMAT(' -- NAME OF FILE CONTAINING THIS SOLUTION ?')             #GB
C 160 FORMAT(' -- INITIAL TIME , FINAL TIME AND TIME STEP ?')           #GB
C 161 FORMAT(' -- ORDER ? ')                                            #GB
C 165 FORMAT(                                                           #GB
C    + ' ** THE RHS VECTOR HAS THE FORM  TEMPS(T) * F(X,Y,Z) '/         #GB
C    + '    I.E. TIME AND SPACE ARE SEPARABLE : '/                      #GB
C    + '    ==> THE RHS VECTOR (D.S. B) CONTAINS THE ''SPACE'' PART'    #GB
C    +/'    ==> THE ''TIME'' PART IS INPUT BY FUNCTION ')               #GB
C 175 FORMAT(                                                           #GB
C    + ' ENTER THE ANALYTIC EXPRESSION OF THIS FUNCTION ( 60 A ) ?'/    #GB
C    + '    EXAMPLE : TEMPS(T) = T + 1. , TYPE T + 1. BETWEEN QUOTES')  #GB
C 180 FORMAT(' -- USING INTERPRETATION FUNCTIONS (YES-NO) ? ')          #GB
C 185 FORMAT(' ** LINK THE FUNCTION TEMPS(T) AT EXECUTION ')            #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO) ?')#GB
C 220 FORMAT(' -- ARE THERE IMPOSED BOUNDARY CONDITIONS (YES-NO) ?')    #GB
C 500 FORMAT(12I6)                                                      #GB
C 510 FORMAT(12(1X,A4))                                                 #GB
C 520 FORMAT(1X,A,/,I6)                                                 #GB
C 530 FORMAT(1X,' TEMPS(T) = '/,A,' ;')                                 #GB
C 540 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7)                                #GB
C 550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE',    #F
     +' LA RESOLUTION TRANSITOIRE ',/,79('*'),/)                        #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  111 FORMAT(' -- TYPE DU PROBLEME : ORDRE 1 : 0 , ORDRE 2 : 2 ? ')     #F
  120 FORMAT(' -- NOM DU FICHIER DE LA MATRICE DE MASSE  ( ',A,' ) ?')  #F
  122 FORMAT(' -- NOM DU FICHIER DES BLOCAGES ( ',A,' ) ?')             #F
  121 FORMAT(' -- COMPOSANTE MASSE DU DAMPING ? ')                      #F
  125 FORMAT(' -- NOM DU FICHIER DE LA MATRICE DE RIGIDITE ( ',A,' ) ?')#F
  126 FORMAT(' -- COMPOSANTE RIGIDITE DU DAMPING ? ')                   #F
  130 FORMAT(' -- NOM DU FICHIER DE LA SOLUTION INITIALE ( ',A,' ) ?')  #F
  135 FORMAT(' -- NOM DU FICHIER DE LA PARTIE CONSTANTE DU SECOND',     #F
     +       ' MEMBRE ( ',A,')  ?')                                     #F
  140 FORMAT(' -- NOM DU FICHIER DU POINTEUR SUR LES NOEUDS (',A,' ) ?')#F
  145 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. ',A,' ?'/       #F
     +       ' ** NIVEAU DIFFERENT DE ',I6,' ET ',I6)                   #F
  150 FORMAT(' -- SAUVER LES SOLUTIONS EN TOUT LES TEMPS (OUI-NON) ?')  #F
  155 FORMAT(' -- NOM DU FICHIER DE SAUVEGARDE DE CES SOLUTIONS ?')     #F
  160 FORMAT(' -- TEMPS INITIAL , TEMPS FINAL ET PAS DE TEMPS ?')       #F
  161 FORMAT(' -- ORDRE ? ')                                            #F
  165 FORMAT(                                                           #F
     + ' ** LE SECOND MEMBRE EST DE LA FORME  TEMPS(T) * F(X,Y,Z) '/    #F
     + '    I.E. TEMPS ET ESPACE SONT DECOUPLABLES : '/                 #F
     + '    ==> LE SECOND MEMBRE ( SD B ) CONTIENT LA PARTIE ''ESPACE'''#F
     +/'    ==> LA PARTIE ''TEMPS'' EST FOURNIE PAR FONCTION ')         #F
  175 FORMAT(                                                           #F
     + ' DONNEZ L''EXPRESSION ANALYTIQUE DE CETTE FONCTION ( 60 A ) ?'/ #F
     + '    EXEMPLE : TEMPS(T) = T + 1. , ON TAPERA T + 1. ENTRE COTES')#F
  180 FORMAT(' -- UTILISER LES FONCTIONS INTERPRETEES (OUI-NON) ? ')    #F
  185 FORMAT(' ** JOINDRE LA FUNCTION TEMPS(T) A L''EXECUTION ')        #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ?')  #F
  220 FORMAT(' -- IL Y A DES CONDITIONS LIMITES FORCEES (OUI-NON) ?')   #F
  500 FORMAT(12I6)                                                      #F
  510 FORMAT(12(1X,A4))                                                 #F
  520 FORMAT(1X,A,/,I6)                                                 #F
  530 FORMAT(1X,' TEMPS(T) = '/,A,' ;')                                 #F
  540 FORMAT(1X,G15.7,1X,G15.7,1X,G15.7)                                #F
  550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #F
C
      END
