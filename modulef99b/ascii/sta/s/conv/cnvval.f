      SUBROUTINE CNVVAL(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DES MODULES DE
C  ---    CALCULS DES ELEMENTS PROPRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1985
C  MODIFICATION : AOUT 90
C  ...................................................................
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOMSD*4,MODULE*6,DATAM(6)*6
      LOGICAL ITEST,ISORT
      DATA DATAM/'ITEINV','LANCMF','LANCZO','QRMODU','SECINV','SSPACE'/
C
      IMPRIM = IINFO('I')
C
      WRITE (IMPRIM,100)
C
C     AFFECTATION DU FICHIER DES DONNEES
C     ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C     LES DONNEES
C     -----------
 1000 WRITE (IMPRIM,270)
      CALL LIBMAJ(MODULE)
      IEMETH = 100
      IF (MODULE.EQ.'1' .OR. MODULE.EQ.DATAM(1)) IEMETH = 1
      IF (MODULE.EQ.'2' .OR. MODULE.EQ.DATAM(2)) IEMETH = 2
      IF (MODULE.EQ.'3' .OR. MODULE.EQ.DATAM(3)) IEMETH = 3
      IF (MODULE.EQ.'4' .OR. MODULE.EQ.DATAM(4)) IEMETH = 4
      IF (MODULE.EQ.'5' .OR. MODULE.EQ.DATAM(5)) IEMETH = 5
      IF (MODULE.EQ.'6' .OR. MODULE.EQ.DATAM(6)) IEMETH = 6
      IF (IEMETH.EQ.100) THEN
         WRITE (IMPRIM,370)
         GOTO 1000
      END IF
      WRITE (NFDATA,500) IEMETH,DATAM(IEMETH)
C
      NOMSD = 'MUA '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIMUAM)
      WRITE (NFDATA,520) NOMFIC,NOMSD,NIMUAM,'MASSE'
      IF (IEMETH.EQ.4) THEN
         NOMSD = 'ATRI'
         WRITE (IMPRIM,130) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIATRI)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIATRI,'RIGIDITE'
      ELSE
         WRITE (IMPRIM,130) NOMSD
         WRITE (IMPRIM,140) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIMUAK)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIMUAK,'RIGIDITE'
      ENDIF
C
 1010 WRITE (IMPRIM,190)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 1010
      IF (ITEST) THEN
         ND = 100
         WRITE (NFDATA,540) ND,'ND'
      ELSE
         ND = 0
         WRITE (NFDATA,540) ND,'ND'
         NOMSD = 'NDL1'
         WRITE (IMPRIM,180) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINDL1)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NINDL1,' '
      ENDIF
C
 1020 WRITE (IMPRIM,200)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 1020
      IF (ITEST) THEN
         NCL = 1
         NOMSD = 'BDCL'
         WRITE (IMPRIM,180) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBDCL)
         WRITE (NFDATA,540) NCL,'NCL'
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIBDCL,' '
      ELSE
         NCL = 0
         WRITE (NFDATA,540) NCL,'NCL'
      ENDIF
C
      NOMSD = 'VVPR'
      WRITE (IMPRIM,160) NOMSD
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(NIVVPR)
      WRITE (NFDATA,520) NOMFIC,NOMSD,NIVVPR,'SORTIE'
C
      IF (IEMETH.EQ.1) THEN
         NOMSD = 'VVPR'
         WRITE (IMPRIM,180) NOMSD
         WRITE (IMPRIM,140) NOMSD
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIVVPR)
         WRITE (NFDATA,520) NOMFIC,NOMSD,NIVVPR,'ENTREE'
      ELSE IF (IEMETH.EQ.2) THEN
         WRITE (IMPRIM,171)
         CALL LIBCAR(NOMFIC)
         WRITE (NFDATA,531) NOMFIC
         WRITE (IMPRIM,172)
         CALL LIBCAR(NOMFIC)
         WRITE (NFDATA,532) NOMFIC
         WRITE (IMPRIM,250)
         CALL LIBENT (NROOT)
         WRITE (IMPRIM,210)
         CALL LIBRSP(EIGMIN)
         WRITE (IMPRIM,220)
         CALL LIBRSP(EIGMAX)
         WRITE (NFDATA,510) EIGMIN,'EIGMIN'
         WRITE (NFDATA,510) EIGMAX,'EIGMAX'
         WRITE (NFDATA,540) NROOT,'NROOT'
      ELSE IF (IEMETH.EQ.3) THEN
         WRITE (IMPRIM,250)
         CALL LIBENT(NROOT)
         WRITE (IMPRIM,240)
         CALL LIBRSP(TETA)
         WRITE (NFDATA,540) NROOT,'NROOT'
         WRITE (NFDATA,510) TETA,'TETA'
      ELSE IF (IEMETH.EQ.4) THEN
 1030    WRITE (IMPRIM,260)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GOTO 1030
         NIVO = 1
         IF (ITEST) NIVO = 0
         WRITE (IMPRIM,240)
         CALL LIBRSP(TETA)
         WRITE (NFDATA,540) NIVO,'NIVO'
         WRITE (NFDATA,510) TETA,'TETA'
      ELSE IF (IEMETH.EQ.5) THEN
         WRITE (IMPRIM,280)
         CALL LIBENT(NROOT)
         WRITE (NFDATA,540) NROOT,'NROOT'
         IF (NROOT.EQ.0) THEN
            WRITE (IMPRIM,220)
            CALL LIBRSP(EIGMAX)
            WRITE (NFDATA,510) EIGMAX,'EIGMAX'
         ENDIF
         WRITE (IMPRIM,240)
         CALL LIBRSP(TETA)
         WRITE (NFDATA,510) TETA,'TETA'
      ELSE IF (IEMETH.EQ.6) THEN
         WRITE (IMPRIM,210)
         CALL LIBRSP(EIGMIN)
         WRITE (IMPRIM,220)
         CALL LIBRSP(EIGMAX)
         WRITE (IMPRIM,240)
         CALL LIBRSP(TETA)
 1040    WRITE (IMPRIM,260)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GOTO 1040
         NEXVEC = 1
         IF (ITEST) NEXVEC = 0
         WRITE (NFDATA,510) EIGMIN,'EIGMIN'
         WRITE (NFDATA,510) EIGMAX,'EIGMAX'
         WRITE (NFDATA,510) TETA,'TETA'
         WRITE (NFDATA,540) NEXVEC,'NEXVEC'
      ENDIF
      NOMFIC = NOMFIS
      CLOSE (NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR',             #GB
C    +' MODULES SOLVING EIGEN PROBLEMS ',/,79('*'),/)                   #GB
C 110 FORMAT(' -- NAME OF FILE TO CREATE ?')                            #GB
C 120 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?'/       #GB
C    +       ' ** MASS MATRIX ')                                        #GB
C 130 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?'/       #GB
C    +       ' ** STIFFNESS MATRIX ')                                   #GB
C 140 FORMAT(' %% THE LEVELS OF THE 2 D.S. ',A,' MUST BE DIFFERENT')    #GB
C 150 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?'/       #GB
C    +       ' ** ( EIGEN VALUES KNOWN ) ')                             #GB
C 160 FORMAT(' -- FILE NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?')      #GB
C 171 FORMAT(' -- AUXILIARY FILE NAME A ?')                             #GB
C 172 FORMAT(' -- AUXILIARY FILE NAME B ?')                             #GB
C 180 FORMAT(' -- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?')       #GB
C 190 FORMAT(' -- THE NUMBER OF D.O.F. IS CONSTANT (YES-NO) ?')         #GB
C 200 FORMAT(' -- ARE THERE PRESCRIBED BOUNDARY CONDITIONS ',           #GB
C    + 'TO INCORPORATE (YES-NO) ?')                                     #GB
C 210 FORMAT(' -- LOWER BOUNDARY FOR THE EIGEN VALUE INTERVAL ?')       #GB
C 220 FORMAT(' -- UPPER BOUNDARY FOR THE EIGEN VALUE INTERVAL ?')       #GB
C 240 FORMAT(' -- TRANSLATION PARAMETER ( 0. EXCEPT PARTICULAR CASE',   #GB
C    +       ' ) ?')                                                    #GB
C 250 FORMAT(' -- NUMBER OF VALUES TO COMPUTE ? ')                      #GB
C 260 FORMAT(' -- COMPUTE ONLY THE EIGEN VALUES (YES-NO) ? ')           #GB
C 270 FORMAT(' -- COMPUTATION METHOD :'/                                #GB
C    +       '    1 OR ITEINV : INVERS ITERATION '/                     #GB
C    +       '    2 OR LANCMF : LANCZO MODIFIED ( PARLETT ) '/          #GB
C    +       '    3 OR LANCZO : LANCZO '/                               #GB
C    +       '    4 OR QRMODU : Q.R. METHOD '/                          #GB
C    +       '    5 OR SECINV : SECANTE AND INVERS ITERATION '/         #GB
C    +       '    6 OR SSPACE : SUBSPACE ')                             #GB
C 370 FORMAT(' %%  CHOICE ERROR ')                                      #GB
C 280 FORMAT(' -- COMPUTE ALL THE VALUES : 0 '/                         #GB
C    +       '     OR NUMBER OF VALUES TO CALCULATE ?')                 #GB
C 500 FORMAT(I6,T41,'$ METHOD : ',A)                                    #GB
C 510 FORMAT(G15.7,T41,'$ ',A)                                          #GB
C 520 FORMAT(1X,A,T41,'$ FILE NAME ',A/I6,T41,'$ AND LEVEL ',A)         #GB
C 531 FORMAT(A,T41,'$ AUXILIARY FILE A')                                #GB
C 532 FORMAT(A,T41,'$ AUXILIARY FILE B')                                #GB
C 540 FORMAT(I6,T41,'$ ',A)                                             #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DES',   #F
     +' MODULES DE CALCULS DES MODES PROPRES ',/,79('*'),/)             #F
  110 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
  120 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?'/       #F
     +       ' ** MATRICE DE MASSE ')                                   #F
  130 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?'/       #F
     +       ' ** MATRICE DE RIGIDITE ')                                #F
  140 FORMAT(' %% LES NIVEAUX DES 2 S.D. ',A,' DOIVENT ETRE DIFFERENTS')#F
  150 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?'/       #F
     +       ' ** ( VALEURS PROPRES  CONNUES ) ')                       #F
  160 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. ',A,' ?')       #F
  171 FORMAT(' -- NOM DU FICHIER AUXILIAIRE A ?')                       #F
  172 FORMAT(' -- NOM DU FICHIER AUXILIAIRE B ?')                       #F
  180 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.E. ',A,' ?')       #F
  190 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ?')  #F
  200 FORMAT(' -- Y A T''IL DES CONDITIONS AUX LIMITES FORCEES ',       #F
     + 'A TRAITER ICI (OUI-NON) ?')                                     #F
  210 FORMAT(' -- BORNE INFERIEURE DE L''INTERVALLE DE CALCUL DES',     #F
     +       ' VALEURS PROPRES ?')                                      #F
  220 FORMAT(' -- BORNE SUPERIEURE DE L''INTERVALLE DE CALCUL DES',     #F
     +       ' VALEURS PROPRES ?')                                      #F
  240 FORMAT(' -- PARAMETRE DE TRANSLATION  ( 0. SAUF CAS PARTICULIER', #F
     +       ' ) ?')                                                    #F
  250 FORMAT(' -- NOMBRE DE VALEURS A CALCULER ? ')                     #F
  260 FORMAT(' -- CALCUL DES VALEURS PROPRES SEULEMENT (OUI-NON) ? ')   #F
  270 FORMAT(' -- METHODE DE CALCUL :'/                                 #F
     +       '    1 OU ITEINV : ITERATIONS INVERSES '/                  #F
     +       '    2 OU LANCMF : LANCZO MODIFIEE ( PARLETT ) '/          #F
     +       '    3 OU LANCZO : LANCZO '/                               #F
     +       '    4 OU QRMODU : METHODE Q.R. '/                         #F
     +       '    5 OU SECINV : SECANTE ET ITERATIONS INVERSES '/       #F
     +       '    6 OU SSPACE : SOUS ESPACE ')                          #F
  370 FORMAT(' %%  ERREUR DE CHOIX ')                                   #F
  280 FORMAT(' -- CALCUL DE TOUTES LES VALEURS : 0 '/                   #F
     +       '     OU NOMBRE DE VALEURS A CALCULER ?')                  #F
  500 FORMAT(I6,T41,'$ METHODE : ',A)                                   #F
  510 FORMAT(G15.7,T41,'$ ',A)                                          #F
  520 FORMAT(1X,A,T41,'$ NOM DU FICHIER ',A/I6,T41,'$ ET NIVEAU ',A)    #F
  531 FORMAT(A,T41,'$ FICHIER AUXILIAIRE A')                            #F
  532 FORMAT(A,T41,'$ FICHIER AUXILIAIRE B')                            #F
  540 FORMAT(I6,T41,'$ ',A)                                             #F
C
      END
