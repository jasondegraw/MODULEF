      SUBROUTINE CNVTRA(M,XM,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE EVOLGE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1984
C  ...................................................................
      CHARACTER*72 NOMFIC,NOMVVP,OUINON*4,NOMSD*4,TEMPS*60
      LOGICAL ITEST,ISORT
      INTEGER M(*)
      REAL XM(*)
C
      IMPRIM = IINFO('IMPRIMANTE')
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DU MODULE TRANSI
C  ----------------------
      NOMSD = 'MUA '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NIMUAM = 0
      WRITE (NFDATA,520) NOMFIC,NIMUAM,NOMSD
C
C
      NOMSD = 'VVPR'
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMVVP)
      NIVVPR = 35
      WRITE (NFDATA,520) NOMVVP,NIVVPR,NOMSD
C
      NOMSD = 'B   '
      WRITE (IMPRIM,130) NOMSD
      CALL LIBCAR(NOMFIC)
      NIB0 = 35
      WRITE (NFDATA,520) NOMFIC,NIB0,NOMSD
C
      WRITE (IMPRIM,135) NOMSD
      CALL LIBCAR(NOMFIC)
      NIBF = 34
      WRITE (NFDATA,520) NOMFIC,NIBF,NOMSD
C
      IETEMP = 0
      WRITE (IMPRIM,165)
      CALL LIBENT(INDF)
      WRITE (NFDATA,505) INDF,'TYPE DE SECOND MEMBRE'
      IF(INDF .EQ. 0) THEN
 1      WRITE (IMPRIM,180)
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
      END IF
C
      NOMSD = 'B   '
      WRITE (IMPRIM,145) NOMSD,NIB0,NIBF
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIBS)
      WRITE (NFDATA,520) NOMFIC,NIBS,NOMSD
C TYPE DU PROBLEME
      WRITE(IMPRIM,230)
      CALL LIBENT(MOPT)
      WRITE (NFDATA,505) MOPT,'TYPE DU PROBLEME'
      IF(MOPT .EQ. 2) THEN
        CALL TRUNIT(NFVVPR)
        CALL OUVRIS(NFVVPR,NOMVVP,'OLD,UNFORMATTED',0)
        CALL SDLEC2(M,NFVVPR,':VVP',IAVVP2,LONG2,NOMSD,NBTA1,NIVVPR)
        NVALPR = M(IAVVP2+1)
        WRITE(NFDATA,231) NVALPR
 231    FORMAT(1X,I4,T40,'$ NOMBRE DE VECTEURS PROPRES') 
        CALL READRE(2,'::XI',IAXI,NVALPR,M,IRET)
        CALL TUER(':VVP',M)
        WRITE(IMPRIM,232) NVALPR
        CALL LIBRSP(COEF)
        IF(COEF .LE. 0.) THEN
          DO 3 I = 1 , NVALPR
            XM(IAXI+I-1) = - COEF
 3        CONTINUE
        ELSE
          XM(IAXI) =   COEF
          DO 4 I = 2 , NVALPR
            CALL LIBRSP(M(IAXI+I-1))
 4        CONTINUE
        END IF
        WRITE (NFDATA,233) (XM(IAXI+I-1),I=1,NVALPR)
        CALL TUER('::XI',M)
      END IF
C 
C  OPTION D'INTEGRATION
      WRITE(IMPRIM,235)
      CALL LIBENT(MINT)
      WRITE (NFDATA,505) MINT,'OPTION D''INTEGRATION'
C
C  OPTION DE CALCUL
C      WRITE(IMPRIM,240)
C      CALL LIBENT(IOPT)
C      WRITE (NFDATA,505) IOPT,'OPTION DE CALCUL'
C
C  NOMBRE DE PAS DE TEMPS
      WRITE(IMPRIM,250)
      CALL LIBENT(NPAS)
      WRITE (NFDATA,505) NPAS,'NOMBRE DE PAS DE TEMPS'
C
C  NOMBRE DE CAS DE CHARGE
      WRITE(IMPRIM,260)
      CALL LIBENT(NDSM)
      WRITE (NFDATA,505) NDSM,'NOMBRE DE CAS DE CHARGE'
C
C  VALEUR DU PAS DE TEMPS
      WRITE(IMPRIM,270)
      CALL LIBRSP(DELTAT)
      WRITE (NFDATA,506) DELTAT,'VALEUR DU PAS DE TEMPS'
C 
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR THE',         #GB
C    +' TRANSIENT SOLUTION ',/,79('*'),/)                               #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' -- NAME OF FILE CONTAINING THE MASS MATRIX ( ',A,' ) ?') #GB
C 122 FORMAT(' -- NAME OF FILE CONTAINING THE IMPOSED CONDITIONS',      #GB
C    +            ' ( ',A,' ) ?')                                       #GB
C 125 FORMAT(' -- NAME OF FILE CONTAINING THE STIFFNESS MATRIX',        #GB
C    +            ' ( ',A,' ) ?')                                       #GB
C 130 FORMAT(' -- NAME OF FILE CONTAINING THE INITIAL SOLUTION',        #GB
C    +            ' ( ',A,' ) ?')                                       #GB
C 135 FORMAT(' -- NAME OF FILE CONTAINING THE CONSTANT PART OF THE',    #GB
C    +       ' RHS VECTOR ( ',A,')  ?')                                 #GB
C 140 FORMAT(' -- NAME OF FILE CONTAINING THE NODAL POINTERS ',         #GB
C    +       '(',A,' ) ?')                                              #GB
C 145 FORMAT(' -- FILE NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?'/      #GB
C    +       ' ** LEVEL DIFFERENT FROM ',I6,' AND ',I6)                 #GB
C 160 FORMAT(' -- INITIAL TIME AND FINAL TIME ?')                       #GB
C 165 FORMAT(                                                           #GB
C    + ' ** THE RHS VECTOR IS OF THE FORM  TEMPS(T) * F(X,Y,Z) '/       #GB
C    + '    I.E. TIME AND SPACE ARE SEPARABLE : '/                      #GB
C    + '    ==> THE RHS VECTOR ( D.S. B ) CONTAINS THE ''SPACE'' PART'  #GB
C    +/'    ==> THE ''TIME'' PART IS GIVEN BY FUNCTION ')               #GB
C 175 FORMAT(                                                           #GB
C    + ' ENTER THE ANALYTICAL EXPRESSION OF THIS FUNCTION ( 60 A ) ?'/  #GB
C    + '    EXAMPLE : TEMPS(T) = T + 1. , TYPE T + 1. BETWEEN QUOTES')  #GB
C 180 FORMAT(' -- USING INTERPRETATION FUNCTIONS (YES-NO)) ? ')         #GB
C 185 FORMAT(' ** LINK THE FUNCTION TEMPS(T) AT EXECUTION ')            #GB
C 210 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO) ?')#GB
C 220 FORMAT(' -- ARE THERE IMPOSED BOUNDARY CONDITIONS (YES-NO) ?')    #GB
C 230 FORMAT(' -- TYPE OF PROBLEM  (MOPT)'/                             #GB
C    +   '    0 PARABOLIC PROBLEM'/                                     #GB
C    +   '    1 HYPERPOLIC PROBLEM '/                                   #GB
C    +   '    2 PROBLEM WITH AMORTISSEMENT')                            #GB
C 232 FORMAT('COEFFICIENTS OF AMORTISSEMENT OF THE ',I2,' EIGEN VALUES' #GB
C    +        ,'    (- PRECEDED BY THE SIGN (-) IF THERE ARE EQUAL -)') #GB
C 233 FORMAT(1X,G15.7,T40,'$ COEF D AMORTISSEMENT ')                    #GB
C 235 FORMAT(' -- NUMERICAL INTEGRATION FORMULA (MINT)'/                #GB
C    +   '    0              ''TRAPEZES'' '/                            #GB
C    +   '    1              SIMPSON'/                                  #GB
C    +   '    2 <= MINT <= 5 GAUSS WITH MINT POINTS')                   #GB
C 240 FORMAT(' -- COMPUTATION OPTION  '/                                #GB
C    +   '    0 SOLUTION AT THE LAST TIME STEP'/                        #GB
C    +   '    1 SOLUTION AT ALL TIME STEP')                             #GB
C 250 FORMAT(' -- NUMBER OF TIME STEP')                                 #GB
C 260 FORMAT(' -- NUMBER OF LOAD CASE')                                 #GB
C 270 FORMAT(' -- VALUE OF THE TIME STEP')                              #GB
C 500 FORMAT(12I6)                                                      #GB
C 505 FORMAT(1X,I6,T40,'$ ', A)                                         #GB
C 506 FORMAT(1X,G15.6,T40,'$ ', A)                                      #GB
C 510 FORMAT(12(1X,A4))                                                 #GB
C 520 FORMAT(1X,A,T40,'$ FILE NAME'                                     #GB
C    +        /I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 530 FORMAT(1X,' TEMPS(T) = '/,A,' ;')                                 #GB
C 540 FORMAT(1X,G15.7,1X,G15.7)                                         #GB
C 550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE',    #F
     +' LA RESOLUTION TRANSITOIRE ',/,79('*'),/)                        #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER DE LA MATRICE DE MASSE  ( ',A,' ) ?')  #F
  125 FORMAT(' -- NOM DU FICHIER CONTENANT LES VALEURS ET VECTEURS '    #F
     +   ,'PROPRES ( ',A,' ) ?')                                        #F
  130 FORMAT(' -- NOM DU FICHIER DE LA SOLUTION INITIALE ( ',A,' ) ?')  #F
  135 FORMAT(' -- NOM DU FICHIER DE LA PARTIE CONSTANTE DU SECOND',     #F
     +       ' MEMBRE ( ',A,')  ?')                                     #F
  140 FORMAT(' -- NOM DU FICHIER DU POINTEUR SUR LES NOEUDS (',A,' ) ?')#F
  145 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. ',A,' ?'/       #F
     +       ' ** NIVEAU DIFFERENT DE ',I6,' ET ',I6)                   #F
  160 FORMAT(' -- TEMPS INITIAL ET TEMPS FINAL ?')                      #F
  165 FORMAT(' -- TYPE DE SECONDS MEMBRES ',/,                          #F
     + '  0 : SI LE SECOND MEMBRE EST DE LA FORME TEMPS(T)*F(X,Y,Z)',/, #F
     + '      I.E. TEMPS ET ESPACE SONT DECOUPLABLES : '/               #F
     + '      ==> LE 2ND MEMBRE (SD B) CONTIENT LA PARTIE ''ESPACE''',/,#F
     + '      ==> LA PARTIE ''TEMPS'' EST FOURNIE PAR FONCTION ',/,     #F
     + '  1 : QUELCONQUE (COMPLIQUE- CF. DOC 63)           ')           #F
  175 FORMAT(                                                           #F
     + ' DONNEZ L''EXPRESSION ANALYTIQUE DE CETTE FONCTION ( 60 A ) ?'/ #F
     + '    EXEMPLE : TEMPS(T) = T + 1. , ON TAPERA T + 1. ENTRE COTES')#F

  180 FORMAT(' -- UTILISER LES FONCTIONS INTERPRETEES (OUI-NON) ? ')    #F
  185 FORMAT(' ** JOINDRE LA FUNCTION TEMPS(T) A L''EXECUTION ')        #F
  210 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ?')  #F
  220 FORMAT(' -- IL Y A DES CONDITIONS LIMITES FORCEES (OUI-NON) ?')   #F
  230 FORMAT(' -- TYPE DU PROBLEME (MOPT)'/                             #F
     +   '    0 FORMULE PARABOLIQUE'/                                   #F
     +   '    1 PROBLEME HYPERPOLIQUE'/                                 #F
     +   '    2 PROBLEME AVEC AMORTISSEMENT')                           #F
  232 FORMAT('COEFFICIENTS D AMORTISSEMENT DES ',I2,' VALEURS PROPRES'  #F
     +        ,'     (- PRECEDE DU SIGNE (-) SI IDENTIQUES -)')         #F
  233 FORMAT(1X,G15.7,T40,'$ COEF D AMORTISSEMENT ')                    #F
  235 FORMAT(' -- FORMULE D''INTEGRATION NUMERIQUE (MINT)'/             #F
     +   '    0              FORMULE DES TRAPEZES'/                     #F
     +   '    1              FORMULE DE SIMPSON'/                       #F
     +   '    2 <= MINT <= 5 FORMULE DE GAUSS A MINT POINTS')           #F
  240 FORMAT(' -- OPTION DE CALCUL '/                                   #F
     +   '    0 SOLUTION AU DERNIER PAS DE TEMPS'/                      #F
     +   '    1 SOLUTION A TOUS LES PAS DE TEMPS')                      #F
  250 FORMAT(' -- NOMBRE DE PAS DE TEMPS')                              #F
  260 FORMAT(' -- NOMBRE DE CAS DE CHARGE')                             #F
  270 FORMAT(' -- VALEUR DU PAS DE TEMPS')                              #F
  500 FORMAT(1X,12I6)                                                   #F
  505 FORMAT(1X,I6,T40,'$ ', A)                                         #F
  506 FORMAT(1X,G15.6,T40,'$ ', A)                                      #F
  510 FORMAT(12(1X,A4))                                                 #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +        /I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  530 FORMAT(1X,' TEMPS(T) = '/,A,' ;')                                 #F
  540 FORMAT(1X,G15.7,1X,G15.7)                                         #F
  550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #F
  560 FORMAT(1X,I4,T40,A30)                                             #F
C
      END
