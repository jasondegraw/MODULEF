      SUBROUTINE CNVTHE(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PREPARATION CONVERSATIONNELLE DES DONNEES DE THELAS (NEW)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1984
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,MI(1020)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE
     +             ,IMPLEC,INILEC,FILLER
      CHARACTER*72 NOMFIC,NOMFIS,NOMSD*4,NNTAE*4,OUINON*4,NOMCOU
      CHARACTER*80 KINFO,NOMFI1*72
      LOGICAL ITEST,ISORT,ITEST1
      DIMENSION IOPT(4),M(*)
      DOUBLE PRECISION D1(100),D2(100)
C
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DE DONNEES
C  --------------------------------
      WRITE (IMPRIM,330)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT(NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  AFFECTATION DE TOUS LES FICHIERS
C  --------------------------------MAIL ------
      NOMSD = 'MAIL'
      WRITE (IMPRIM,110) NOMSD
      CALL LIBCAR(NOMFIC)
      NIMAIL = 1
      WRITE (NFDATA,520) NOMFIC,NIMAIL,NOMSD
C                                  COOR ------
      NOMSD = 'COOR'
      WRITE (IMPRIM,110) NOMSD
      CALL LIBCAR(NOMFIC)
      NICOOR = 1
      WRITE (NFDATA,520) NOMFIC,NICOOR,NOMSD
C                                  TAE  ------
      WRITE (IMPRIM,130)
      CALL LIBCAR(NOMFIC)
      NITAE = 1
      WRITE (NFDATA,520) NOMFIC,NITAE,'TAE '
    1 WRITE (IMPRIM,180)
      NTTAE = 0
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( ITEST ) THEN
         WRITE (IMPRIM,190)
         CALL LECTU1(1,NTTAE)
      END IF
      WRITE (NFDATA,500) NTTAE
C
C    POBA EST UTILE ?
C    ----------------
    2 WRITE (IMPRIM,120)
      NFPOBA = 0
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      IF ( ITEST ) THEN
        NOMFI1 = KINFO('POBA')
         NFPOBA = 1
         WRITE (NFDATA,505) NFPOBA,'POBA'
         WRITE (NFDATA,510) NOMFI1
                    ELSE
         WRITE (NFDATA,505) NFPOBA,'POBA'
      END IF
C                                  MILI ------
      NOMSD  = 'MILI'
      IEMILI = 0
    3 CONTINUE
      WRITE (IMPRIM,170) NOMSD
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 3
      IF ( ITEST ) THEN
         IEMILI = 1
         WRITE (IMPRIM,110) NOMSD
         CALL LIBCAR(NOMFIC)
         NIMILI = 1
         WRITE (NFDATA,505) IEMILI,NOMSD
         WRITE (NFDATA,520) NOMFIC,NIMILI,NOMSD
                   ELSE
         WRITE (NFDATA,505) IEMILI,NOMSD
      END IF
C                                  FORC ------
      NOMSD  = 'FORC'
      IEFORC = 0
    4 CONTINUE
      WRITE (IMPRIM,170) NOMSD
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 4
      IF ( ITEST ) THEN
         IEFORC = 1
         WRITE (IMPRIM,110) NOMSD
         CALL LIBCAR(NOMFIC)
         NIFORC = 1
         WRITE (NFDATA,505) IEFORC,NOMSD
         WRITE (NFDATA,520) NOMFIC,NIFORC,NOMSD
                   ELSE
         WRITE (NFDATA,505) IEFORC,NOMSD
      END IF
C
C    PROVENANCE DU PROBLEME
C    ----------------------
      WRITE (IMPRIM,240)
      CALL LECTU1(1,NPROV)
      WRITE (NFDATA,515) NPROV
      NTHELA = 0
C
C    TRAITEMENT PARTICULIER
C    ----------------------
      IF ( NPROV .EQ. 2  .OR. NPROV .EQ. 4 ) THEN
         WRITE (IMPRIM,250)
         CALL LECTU1(1,NTHELA)
         WRITE (NFDATA,525) NTHELA
         IF ( NTHELA .EQ. 2  .OR.  NTHELA .EQ. 3 ) THEN
C                                  B    ------
            NOMSD = 'B   '
            WRITE (IMPRIM,110) NOMSD
            CALL LIBCAR(NOMFIC)
            NIB0 =0
            WRITE (NFDATA,520) NOMFIC,NIB0,NOMSD
    5       WRITE (IMPRIM,160)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 5
            ND = 0
            IF ( .NOT. ITEST ) THEN
C                                  NDL1 ------
               ND = 1
               WRITE (NFDATA,530) ND
               NOMSD = 'NDL1'
               WRITE (IMPRIM,110) NOMSD
               CALL LIBCAR(NOMFIC)
               NINDL1 = 0
               WRITE (NFDATA,520) NOMFIC,NINDL1,NOMSD
                               ELSE
               WRITE (NFDATA,530) ND
            END IF
         END IF
      ELSE IF (NPROV .EQ. 3) THEN
C
C       CAS DES LIGNES DE COURANT RESTAURATION DE LA S.D B VITESSE
         NOMSD = 'B   '
         WRITE(IMPRIM,110) NOMSD
         CALL LIBCAR(NOMFIC)
         NIVB = 1
         WRITE(NFDATA,520) NOMFIC,NIVB,NOMSD
      END IF
C
C    LE TABLEAU IOPT(*)
C    ------------------
      WRITE(IMPRIM,260)
      IOPT(1) = 0
    6 CONTINUE
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 6
      IF ( ITEST ) THEN
         IOPT(1) = 1
    7    WRITE (IMPRIM,265)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST1,ISORT)
         IF ( ISORT ) GO TO 7
         IF ( ITEST1 ) IOPT(1) = 2
      END IF
C
    8 CONTINUE
      IOPT(2) = 0
      WRITE (IMPRIM,270)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 8
      IF ( ITEST ) THEN
         IOPT(2) = 1
         IF (NPROV.EQ.4) IOPT(2) = 101
      END IF
C
    9 CONTINUE
      IOPT(3) = 0
      WRITE (IMPRIM,280)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 9
      IF ( ITEST ) THEN
         IOPT(3) = 1
         IF (NPROV.EQ.4) IOPT(3) = 101
      END IF
C
   10 CONTINUE
      IOPT(4) = 0
      IF ( NPROV .EQ. 1 ) WRITE (IMPRIM,300)
      IF ( NPROV .EQ. 2  .OR. NPROV .EQ. 4 ) WRITE (IMPRIM,310)
      IF ( NPROV .NE. 3 ) THEN
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,ITEST,ISORT)
        IF ( ISORT ) GO TO 10
        IF ( ITEST ) THEN 
           IOPT(4) = 1
           IF (NPROV.EQ.4) IOPT(4) = 101
        END IF
      ENDIF
C
      WRITE (NFDATA,535) IOPT(1),IOPT(2),IOPT(3),IOPT(4)
C
C    COMBINAISONS LINEAIRES - SI PAS DE PERTE
C    ----------------------
      NL = 0
      NNTAE = ':RIE'
      IF (IOPT(1) .GT. 0  .AND. IOPT(2) .GT. 0 .AND. NPROV .NE. 4) THEN
   11    WRITE (IMPRIM,200)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 11
         IF ( ITEST ) THEN
            WRITE (IMPRIM,210)
            CALL LECTU1(1,NL)
            WRITE (IMPRIM,230)
            CALL LIBMAJ(NNTAE)
            DO 12 K=1,NL
               WRITE (IMPRIM,220) K
               CALL LIBRDP(D1(K))
               CALL LIBRDP(D2(K))
   12       CONTINUE
         END IF
      END IF
C
      WRITE (NFDATA,540) NNTAE,NL
      IF ( NL .NE. 0 ) THEN
         DO 13 J=1,NL
            WRITE (NFDATA,545) D1(J),D2(J)
   13    CONTINUE
      END IF
      WRITE(IMPRIM,290)
      CALL LIBMAJ(NOMCOU)
      CALL LIBENT(LVECT)
      WRITE (NFDATA,550) NOMCOU,LVECT
      IF ( NTTAE .NE. 0 ) THEN
         CALL LITAB(NTTAE,NFDATA,'TAE ',NRET)
      END IF
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,'CONVERSATIONAL DATA CREATION OF THENEW'         #GB
C    +,/,79('*'),/)                                                     #GB
C 110 FORMAT(' -- FILE NAME OF INPUT D.S. ',A,' ?')                     #GB
C 120 FORMAT(' -- DO YOU USE THE POBA FILE (YES-NO) ?'/                 #GB
C    +       '    ( BASIS POLYNOMIALS ... IN DIRECT ACCESS )')          #GB
C 130 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. TAE  ?')                 #GB
C 160 FORMAT(' -- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO) ?')#GB
C 170 FORMAT(' -- DO YOU USE THE D.S. ',A,' (YES-NO) ?')                #GB
C 180 FORMAT(' -- ARE THERE ASSOCIATED TABLES (YES-NO) ?')              #GB
C 190 FORMAT(' -- NUMBER OF TABLES TO ASSOCIATE WITH  LA SD TAE ?')     #GB
C 200 FORMAT(' -- ARE THERE LINEAR MASS-STIFFNESS COMBINATIONS',        #GB
C    +          ' (YES-NO) ?')                                          #GB
C 210 FORMAT(' -- NUMBER OF LINEAR MASS-STIFFNESS COMBINATIONS ?')      #GB
C 220 FORMAT(' -- COEFFICIENTS OF COMBINATION NUMBER :',I6,' ?')        #GB
C 230 FORMAT(' -- NAME (4 CHARACTERS ) OF THE TABLE WITH THESE',        #GB
C    +       ' VALUES ?')                                               #GB
C 240 FORMAT(' -- TYPE OF PROBLEM                        (NPROV) ?'/    #GB
C    +       '        1 : THERMAL, 2 : ELASTIC , 3 :',                  #GB
C    +         ' STREAMLINES', '4 : ELASTIC WITH LOSSES ')              #GB
C 250 FORMAT(' -- TREATMENT INDICATOR                   (NTHELA) ?'/    #GB
C    +       '    0 : CLASSICAL PROBLEM '/                              #GB
C    +       '    2 : ELASTICITY + THERMAL COUPLING '/                  #GB
C    +       '    3 : ELASTICITY + THIS COUPLING + INITIAL STRESSES'/   #GB
C    +       '    4 : ELASTICITY + INITIAL STRESSES ')                  #GB
C 260 FORMAT(' -- COMPUTE THE MASS MATRIX (YES-NO) ?')                  #GB
C 265 FORMAT(' -- IT MAY BE DIAGONAL (YES-NO) ?')                       #GB
C 270 FORMAT(' -- COMPUTE THE STIFFNESS MATRIX (YES-NO) ?')             #GB
C 280 FORMAT(' -- COMPUTE THE RHS VECTORS(S) (YES-NO) ?')               #GB
C 290 FORMAT(' -- FILE NAME OF COLOURS (NOMCOU) OR EMPTY ',/            #GB
C    +       '    AND MAX LENGTH OF THE VECTORS (LVECT)')               #GB
C 300 FORMAT(' -- COMPUTE FLUX (YES-NO) ?')                             #GB
C 310 FORMAT(' -- COMPUTE STRESSES (YES-NO) ?')                         #GB
C 330 FORMAT(' -- NAME OF FILE TO CREATE ?')                            #GB
C 500 FORMAT(I6,T40,'$ NTTAE')                                          #GB
C 505 FORMAT(I6,T40,'$ 1 IF ',A,' IS USED , 0 IF NOT')                  #GB
C 510 FORMAT(1X,A,/,T40,'$ POBA FILE NAME')                             #GB
C 515 FORMAT(I6,T40,'$ NPROV')                                          #GB
C 520 FORMAT(1X,A,T40,'$ NFILE NAME'                                    #GB
C    +       /,I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 525 FORMAT(I6,T40,'$ NTHELA ')                                        #GB
C 530 FORMAT(I6,T40,'$ ND ')                                            #GB
C 535 FORMAT(4I6,T40,'$ IOPT(*) ')                                      #GB
C 540 FORMAT(1X,A,I6,T40,'$ NAME OF TABLE OF B.C. AND NUMBER OF B.C.')  #GB
C 545 FORMAT(1X,D15.7,1X,D15.7,T40,'$ B.C. COEFFICIENTS')               #GB
C 550 FORMAT(1X,A6,1X,I6,T40,'$ NOMCOU LVECT')                          #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE THENE#F
     +W',/,79('*'),/)                                                   #F
  110 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. ',A,' ?')                 #F
  120 FORMAT(' -- UTILISEZ-VOUS LE FICHIER POBA (OUI-NON) ?'/           #F
     +       '    ( POLYNOMES DE BASE ... EN ACCES DIRECT )')           #F
  130 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. TAE  ?')                  #F
  160 FORMAT(' -- LE NOMBRE DE DL PAR NOEUD EST CONSTANT (OUI-NON) ?')  #F
  170 FORMAT(' -- UTILISEZ-VOUS LA S.D. ',A,' (OUI-NON) ?')             #F
  180 FORMAT(' -- Y A T''IL DES TABLEAUX A ASSOCIER (OUI-NON) ?')       #F
  190 FORMAT(' -- NOMBRE DE TABLEAUX A ASSOCIER A LA SD TAE ?')         #F
  200 FORMAT(' -- Y A T''IL DES COMBINAISONS LINEAIRES MASSE-RAIDEUR',  #F
     +          ' (OUI-NON) ?')                                         #F
  210 FORMAT(' -- NOMBRE DE COMBINAISONS LINEAIRES MASSE-RAIDEUR ?')    #F
  220 FORMAT(' -- COEFFICIENTS DE LA COMBINAISON NUMERO :',I6,' ?')     #F
  230 FORMAT(' -- NOM (4 CARACTERES ) DU TABLEAU DE CES VALEURS ?')     #F
  240 FORMAT(' -- PROVENANCE DU PROBLEME                  (NPROV) ?'/   #F
     +       '        1 : THERMIQUE'/                                   #F
     +       '        2 : ELASTICITE'/                                  #F
     +       '        3 : LIGNES DE COURANT'/                           #F
     +       '        4 : ELASTICITE AVEC PERTES ')                     #F
  250 FORMAT(' -- INDICATEUR DE TRAITEMENT               (NTHELA) ?'/   #F
     +       '    0 : PROBLEME CLASSIQUE '/                             #F
     +       '    2 : ELASTICITE + COUPLAGE THERMIQUE '/                #F
     +       '    3 : ELASTICITE + CE COUPLAGE + CONTRAINTES INITIALES'/#F
     +       '    4 : ELASTICITE + CONTRAINTES INITIALES ')             #F
  260 FORMAT(' -- CALCUL DE LA MATRICE DE MASSE (OUI-NON) ?')           #F
  265 FORMAT(' -- ELLE PEUT ETRE DIAGONALE (OUI-NON) ?')                #F
  270 FORMAT(' -- CALCUL DE LA MATRICE DE RAIDEUR (OUI-NON) ?')         #F
  280 FORMAT(' -- CALCUL DU OU DES SECONDS MEMBRES (OUI-NON) ?')        #F
  290 FORMAT(' -- NOM DU TABLEAU DES COULEURS (NOMCOU) OU VIDE ',/      #F
     +       '     ET LONG MAX DES VECTEURS (LVECT)')                   #F
  300 FORMAT(' -- CALCUL DU FLUX (OUI-NON) ?')                          #F
  310 FORMAT(' -- CALCUL DES CONTRAINTES (OUI-NON) ?')                  #F
  330 FORMAT(' -- NOM DU FICHIER A CREER ?')                            #F
  500 FORMAT(I6,T40,'$ NTTAE')                                          #F
  505 FORMAT(I6,T40,'$ 1 SI ',A,' EST UTILISEE , 0 SINON')              #F
  510 FORMAT(1X,A,/,T40,'$ NOM DU FICHIER POBA')                        #F
  515 FORMAT(I6,T40,'$ NPROV')                                          #F
  520 FORMAT(1X,A,T40,'$ NOM DU FICHIER'                                #F
     +       /,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  525 FORMAT(I6,T40,'$ NTHELA ')                                        #F
  530 FORMAT(I6,T40,'$ ND ')                                            #F
  535 FORMAT(4I6,T40,'$ IOPT(*) ')                                      #F
  540 FORMAT(1X,A,I6,T40,'$ NOM DU TABLEAU DES CL ET NOMBRE DE CL')     #F
  545 FORMAT(1X,D15.7,1X,D15.7,T40,'$ COEFFICIENTS DES CL')             #F
  550 FORMAT(1X,A6,1X,I6,T40,'$ NOMCOU LVECT')                          #F
C
      END
