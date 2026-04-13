      SUBROUTINE CNVELN(M,XM,NOMFIC,NFDATA,DETAIL,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER LES DONNEES POUR PRELA3 ET GDEFIN
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,NOMG,NOMFIS,OUINON*4,CT*2
      LOGICAL ISORT,ITEST,DETAIL
      DIMENSION M(*),XM(*),NOPRE(99)
C
C    LECTURE DES DONNEES
C    -------------------
C     ---  APPEL DIRECT  ---
C
C    AFFECTATION DU FICHIER DE DONNEES
C    ---------------------------------
         IMPRIM = IINFO('I')
         WRITE (IMPRIM,109)
         CALL LIBCAR(NOMFIC)
         NOMFIS = NOMFIC
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,' ',0,IOSTAT)
C
C     PREMIERES LECTURES
C    --------------------
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,110)
         CALL LIBMAJ(NOMG)
         WRITE (NFDATA,500) NOMG
    1    WRITE (IMPRIM,111)
C        -----------      LECTURE DU TYPE DE CALCUL
         CALL LIBENT(NTYPE)
         IF(NTYPE .LT. 1 .OR. NTYPE .GT. 7)  GO TO 1
         WRITE(IMPRIM,134)
         CALL LIBENT(ICONT)
         CALL LIBRSP(PENAL)
         IF ( NTYPE .EQ. 1 .OR. NTYPE .EQ. 2 .OR. NTYPE .EQ.7) THEN
            IEAXI = 0
         ELSE IF (NTYPE .EQ. 3 .OR. NTYPE .EQ. 4) THEN
            IEAXI = 1
         ELSE IF (NTYPE .EQ. 5 .OR. NTYPE .EQ. 6) THEN
            IEAXI = 2
         END IF
C        ---------------------  LECTURE DE MODE
    2    WRITE (IMPRIM,112)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF(ISORT) GO TO 2
         MODE = 3
         IF(ITEST) MODE = -1
         WRITE (NFDATA,501) NTYPE,MODE
         WRITE(NFDATA,502) IEAXI
C             LECTURE DU NBRE DE FACES SOUMISES A PRESSION
         WRITE(IMPRIM,125)
         CALL LIBENT(NBRE)
         WRITE(IMPRIM,1250)
         CALL LIBENT(NBREA)
C
C        SUBROUTINE EFFORT ET PRESS
C        --------------------------
      NDSD   = 0
      ICOUR1 = 0
      ICOUR2 = 0
      ICOUR3 = 0
      NNR    = 0
      NDIMV  = 2
      IF(NTYPE.GT.2)NDIMV=3
      IF(MODE.EQ.3) THEN
            WRITE(IMPRIM,126)
            CALL LIBENT(NDSD)
            CALL LIBENT(NNR)
   11       WRITE(IMPRIM,320) (NNR+NDSD)*NDIMV
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF(ISORT) GO TO 11
            IF(ITEST) THEN
                  ICOUR1=1
            ELSE
                   WRITE(IMPRIM,330)
            END IF
      END IF
      IF(NBRE.GT.0)THEN
   10       WRITE (IMPRIM,321) NBRE
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 10
            IF ( ITEST ) THEN
               ICOUR2 = 1
            ELSE
                WRITE(IMPRIM,331) NBRE
            END IF
         END IF
       IF(NBREA .GT. 0)THEN
 1000       WRITE (IMPRIM,3210) NBREA
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 1000
            IF ( ITEST ) THEN
               ICOUR3 = 1
            ELSE
                WRITE(IMPRIM,3310) NDSD
            END IF
         END IF
         ICOU = MAX(ICOUR1,ICOUR2,ICOUR3)
         WRITE(NFDATA,640) ICOU
         ICHOIX = 0
         IF(ICOU.EQ.1) CALL ELNLIN(M,NFDATA,NDSD*ICOUR1,
     +         NDIMV,NNR*ICOUR1,NBRE*ICOUR2,NDSD*ICOUR3,
     +         NOPRE,ICHOIX)
C
C              LECTURE DE RR,E1(NDSD),NOPRE(NBRE)
C                  SI MODE=3
C                  ---------
         IF(MODE.EQ.3) THEN
               WRITE(IMPRIM,127)
               WRITE(NFDATA,535) PENAL
               CALL LIBRSP(RR)
               WRITE(NFDATA,531) RR
               DO 19 I=1,NDSD
                     WRITE(IMPRIM,128) I
                     CALL LIBRSP(E1)
                     WRITE(NFDATA,532) E1,I
   19          CONTINUE
               WRITE(NFDATA,533) NBRE
               IF (NBRE.GT.0) THEN
                  IF (ICOUR2 .NE. 1) THEN
                    DO 18 I=1,NBRE
                         WRITE(IMPRIM,129) I
                         CALL LIBENT(NOPRE(I))
   18               CONTINUE
                  END IF
                  DO 180 I = 1,NBRE
                    WRITE(NFDATA,534) NOPRE(I),I
  180             CONTINUE
               END  IF
         END IF
C              LECTURE DE NITER MODE EPSICH
C              ----------------------------
         WRITE(IMPRIM,130)
         CALL LIBENT(NITER)
         CALL LIBENT(NIT)
         WRITE(NFDATA,536) ICONT
         WRITE(NFDATA,503) NITER,NIT,MODE
         WRITE(IMPRIM,131)
         CALL LIBRSP(EPSICH)
         WRITE(NFDATA,504) EPSICH
         IF (ICONT.GT.0) WRITE(NFDATA,535) PENAL
C                LECTURE DE E2 ET A (MODE=3)
         IF (MODE.EQ.3) THEN
              NBRC   = 3
              WRITE(NFDATA,505) NBRC
              CALL READRE(2,'CTES',IACTES,NDSD*NBRC,M,N)
              DO 20 I=1,NDSD
                    WRITE(IMPRIM,132) I
                    CALL LIBRSP(XM(IACTES+I-1))
                    WRITE(IMPRIM,135) I
                    CALL LIBRSP(XM(IACTES+2*NDSD+I-1))
                    IF (XM(IACTES+2*NDSD+I-1) .LT. .5) THEN
                       CT = 'E3'
                    ELSE
                       CT = 'AA'
                    END IF
                    WRITE(IMPRIM,133) CT ,I
                    CALL LIBRSP(XM(IACTES+NDSD+I-1))
   20         CONTINUE
                    WRITE(NFDATA,506) (XM(IACTES+I-1),I=1,NDSD)
                    WRITE(NFDATA,507) (XM(IACTES+NDSD+I-1),I=1,NDSD)
                    WRITE(NFDATA,508) (XM(IACTES+2*NDSD+I-1),I=1,NDSD)
         END IF
      NOMFIC = NOMFIS
      CLOSE (NFDATA)
C
C 100 FORMAT(1X,78('*')/' CONVERSATIONAL DATA CREATION FOR',            #GB
C    +                  ' PRELA3 AND GDEFIN '/1X,78('*')/)              #GB
C 109 FORMAT(' --  NAME OF DATA FILE TO CREATE ?')                      #GB
C 110 FORMAT(' --  GENERIC NAME OF THE FILES CONTAINING THE D.S. ?'/    #GB
C    + '     ATTENTION : THE NAME OF THE INPUT D.S. NOPO,MAIL,COOR,',   #GB
C    + 'BDCL MUST BE OF TYPE NAME.NOPO NAME.MAIL...')                   #GB
C 111 FORMAT(' --  TYPE OF CALCULUS : ',                                #GB
C    +            'PLANE DEFORMATIONS                        (1) ? '    #GB
C    +  /T18,'OU   PLANE STRESSES                            (2) ? '    #GB
C    +  /T18,'OU   AXISYMETRIC WITHOUT TORSION - TRIANGLES   (3) ?'     #GB
C    +  /T18,'OU   AXISYMETRIC WITHOUT TORSION - QUADRANGLES (4) ?'     #GB
C    +  /T18,'OU   AXISYMETRIC WITH TORSION    - TRIANGLES   (5) ?'     #GB
C    +  /T18,'OU   AXISYMETRIC WITH TORSION    - QUADRANGLES (6) ?'     #GB
C    +  /T18,'OU   TRIDIMENSIONNEL CALCULUS                  (7) ?'     #GB
C    +  /1X,'   == TYPE 1 OR 2 OR 3 OR 4 OR 5 FOLLOWING THE CASE '      #GB
C    +  ,'CHOSEN!')                                                     #GB
C 112 FORMAT(' --  DOES IT CONCERN A CALCULUS ALREADY STARTED WHICH'    #GB
C    +   /1X,'     YOU WISH TO CONTINUE (YES-NO) ?')                    #GB
C 125 FORMAT(' -- NUMBER OF FACES SUBJECT TO PRESSURE ? ')              #GB
C1250 FORMAT(' -- NUMBER OF NON-ISOTROPIC SUB-DOMAINS ? ')              #GB
C 126 FORMAT(' -- NUMBER OFG SUB-DOMAINS (NDSD) AND NUMBER OF',         #GB
C    +      ' REFERENCE NUMBERS (NNR)?')                                #GB
C 127 FORMAT(' -- REGULARISATION (CONVERGENCE) PARAMETER RR?'           #GB
C    +      /1X,'(WE SUGGEST RR=10.)')                                  #GB
C 128 FORMAT(' -- VALUE OF E1 FOR SUB-DOMAIN',I6,'?')                   #GB
C 129 FORMAT(' -- REFERENCE NUMBER OF THE',I6,                          #GB
C    + ' TH FACE SUBJECT TO PRESSURE ?')                                #GB
C 130 FORMAT(' NUMBER OF ITERATIONS AND SUB-ITERATIONS DESIRED ?',      #GB
C    +  /,1X,'N.B: 0 SUB-ITERATIONS CORRESPONDS TO THE MORENO ALG.')    #GB
C 131 FORMAT(' --  RELATIVE PRECISION DESIRED ?'                        #GB
C    +      /1X,'(WE SUGGEST 1.E-6)')                                   #GB
C 132 FORMAT(' -- VALUE OF E2 FOR THE SUB-DOMAIN',I6,'?')               #GB
C 133 FORMAT(' -- VALUE OF ',A,' FOR THE SUB-DOMAIN',I6,'?',            #GB
C    +   /1X,' (CHOOSE AA>E1*1.E6 IF WE CONSIDER'                       #GB
C    +  /1X,' ISOTROPIC INCOMPRESSIBLE MATERIALS)')                     #GB
C 134 FORMAT(' -- PRESENCE( ICONT= 1) OR ABSENCE (ICONT=0) OF'          #GB
C    +   ,/,' CONTACT CONDITIONS + PENALTY VALUE'                       #GB
C    +   ,' (PENAL)',/,' ICONT PENAL?')                                 #GB
C 135 FORMAT(' -- VALUE OF XISO FOR THE SUB-DOMAIN',I6,'?',             #GB
C    + /1X,' (XISO = 0 IF NON-ISOTROPIC XISO = 1 IF ISOTROPIC)')        #GB
C 320 FORMAT(' --  WOULD YOU LIKE TO INPUT THE ',I4,' FORCES',          #GB
C    +          ' AS INTERPRETATION FUNCTIONS (YES-NO) ?'/              #GB
C    +          'IT IS NECESSARY TO ENTER THE FORCE FOR ALL THE D.S.'   #GB
C    +          ,' AND ALL THE REFERENCED FACES')                       #GB
C 330 FORMAT(' ** LINK THE FUNCTION EFFORTS AT EXECUTION IN ORDER TO',  #GB
C    +          ' DESCRIBE THE DEAD LOAD DESITIES')                     #GB
C 321 FORMAT(' --  WOULD YOU LIKE TO ENTER THE ',I4,' PRESSURES',       #GB
C    +          ' AS INTERPRETATION FUNCTIONS (YES-NO) ?')              #GB
C3210 FORMAT(' --  WOULD YOU LIKE TO ENTER THE ',I4,' DIRECT',          #GB
C    +          ' AS INTERPRETATION FUNCTIONS (YES-NO) ?')              #GB
C 331 FORMAT(' ** LINK THE FUNCTION PRESS AT EXECUTION IN ORDER TO',    #GB
C    +          ' DSCRIBE THE PRESSURE ON THE ',I4,' FACES ')           #GB
C3310 FORMAT(' ** LINK THE FUNCTION DIRECT AT EXECUTION IN ORDER TO',   #GB
C    +          ' DESCRIBE THE DIRECTION OF THE FIBRES OF THE',I4,      #GB
C    +          ' SUB-DOMAINS  ')                                       #GB
C 500 FORMAT(A,T41,'$ GENERIC NAME OF FILES')                           #GB
C 501 FORMAT(2I6,T41,'$ TYPE AND MODE OF CALCULUS')                     #GB
C 502 FORMAT(I6,T41,'$ IEAXI')                                          #GB
C 503 FORMAT(3I6,T41,'$ NITER NIT MODE')                                #GB
C 504 FORMAT(G15.7,T41,'$ EPSICH')                                      #GB
C 505 FORMAT(I6,T41,'$ NUMBER OF ELASTIC CONSTANTS OUTSIDE E1')         #GB
C 506 FORMAT(2G15.7,T41,'$ E2' )                                        #GB
C 507 FORMAT(2G15.7,T41,'$ AA (XISO=0)OU E3 (XISO=1)')                  #GB
C 508 FORMAT(2G15.7,T41,'$ XISO')                                       #GB
C 531 FORMAT(G15.7,T41,'$ RR')                                          #GB
C 532 FORMAT(G15.7,T41,'$ E1 POUR LE SD',I6)                            #GB
C 533 FORMAT(I6,T31,'$NUMBER OF FACES SUBJECT TO PRESSURE')             #GB
C 534 FORMAT(I6,T21,'$ NO OF THE',I4,'FACE SUBJECT TO PRESSURE')        #GB
C5330 FORMAT(I6,T31,'$NUMBER OF NON-ISOTROPIC SUB-DOMAINS')             #GB
C5340 FORMAT(I6,T21,'$ NO OF THE',I4,'NON-ISOTROPIC SUB-DOMAIN')        #GB
C 535 FORMAT(G15.7,T41,'$ PENAL')                                       #GB
C 536 FORMAT(I6,T41,'$ ICONT')                                          #GB
C 640 FORMAT(I6,T41,'$ 1 IF INTERPRETATION FUNCTIONS ')                 #GB
C
  100 FORMAT(1X,78('*')/' CREATION CONVERSATIONNELLE DES DONNEES POUR', #F
     +                  ' PRELA3 ET GDEFIN '/1X,78('*')/)               #F
  109 FORMAT(' --  NOM DU FICHIER DE DONNEES A CREER ?')                #F
  110 FORMAT(' --  NOM GENERIQUE DES FICHIERS  ?'/                      #F
     +       '     ATTENTION : LE NOM DES S.D.E NOPO,MAIL,COOR,',       #F
     +       'BDCL DOIT ETRE DU TYPE NOM.NOPO NOM.MAIL...')             #F
  111 FORMAT(' --  TYPE DU CALCUL : ',                                  #F
     +            'DEFORMATIONS PLANES                      (1) ? '     #F
     +  /T18,'OU   CONTRAINTES  PLANES                      (2) ? '     #F
     +  /T18,'OU   AXISYMETRIQUE SANS TORSION - TRIANGLES   (3) ?'      #F
     +  /T18,'OU   AXISYMETRIQUE SANS TORSION - QUADRANGLES (4) ?'      #F
     +  /T18,'OU   AXISYMETRIQUE AVEC TORSION - TRIANGLES   (5) ?'      #F
     +  /T18,'OU   AXISYMETRIQUE AVEC TORSION - QUADRANGLES (6) ?'      #F
     +  /T18,'OU   CALCUL TRIDIMENSIONNEL                   (7) ?'      #F
     +  /1X,'   == TAPER 1 OU 2 OU 3 OU 4 OU 5 SUIVANT LE CAS CHOISI!') #F
  112 FORMAT(' --  S AGIT-IL D UN CALCUL DEJA COMMENCE QUE VOUS '       #F
     +   /1X,'     DESIREZ CONTINUER (OUI-NON) ?')                      #F
  125 FORMAT(' -- NOMBRE DE FACES SOUMISES A PRESSION ? ')              #F
 1250 FORMAT(' -- NOMBRE DE SOUS-DOMAINES ANISOTROPES ? ')              #F
  126 FORMAT(' -- NOMBRE DE SOUSDOMAINES (NDSD) ET NOMBRE DE',          #F
     +      ' NUMEROS DE REFERENCE(NNR)?')                              #F
  127 FORMAT(' -- PARAMETRE DE REGULARISATION RR?'                      #F
     +      /1X,'(ON CONSEILLE RR=10.)')                                #F
  128 FORMAT(' -- VALEUR DE E1 POUR LE SD',I6,'?')                      #F
  129 FORMAT(' -- NUMERO DE REFERENCE DE LA',I6,                        #F
     + ' EME FACE SOUMISE A PRESSION?')                                 #F
  130 FORMAT(' NOMBRE D''ITERATIONS ET DE SOUS ITERATIONS SOUHAITEES ?',#F
     +  /,1X,'N.B: 0 SOUS ITER CORESPOND A L ALG DE MORENO')            #F
  131 FORMAT(' -- PRECISION RELATIVE SOUHAITEE ?'                       #F
     +      /1X,'(ON CONSEILLE 1.E-6)')                                 #F
  132 FORMAT(' -- VALEUR DE E2 POUR LE SD',I6,'?')                      #F
  133 FORMAT(' -- VALEUR DE ',A,' POUR LE SD',I6,'?',                   #F
     +   /1X,' (PRENDRE AA>E1*1.E6 SI ON CONSIDERE DES'                 #F
     +  /1X,'  MATERIAUX ISOTROPES INCOMPRESSIBLES)')                   #F
  134 FORMAT(' -- PRESENCE( ICONT= 1) OU ABSENCE (ICONT=0) DE'          #F
     +   ,/,' CONDITIONS DE CONTACT + VALEUR DE PENALISATION'           #F
     +   ,' (PENAL)',/,' ICONT PENAL?')                                 #F
  135 FORMAT(' -- VALEUR DE XISO POUR LE SD',I6,'?',                    #F
     + /1X,' (XISO = 0 SI ANISOTROPE XISO = 1 SI ISOTROPE)')            #F
  320 FORMAT(' --  VOULEZ VOUS DONNER LES ',I4,' EFFORTS',              #F
     +          ' COMME FONCTIONS INTERPRETEES (OUI-NON) ?'/            #F
     +          'IL FAUT DONNER EFFORT POUR TOUS LES S.D ET'            #F
     +          ,' TOUTES LES FACES REFERENCEES')                       #F
  330 FORMAT(' ** JOINDRE A L''EXECUTION LA FONCTION EFFORT POUR',      #F
     +          ' DECRIRE LES DENSITES DE CHARGES MORTES ')             #F
  321 FORMAT(' --  VOULEZ VOUS DONNER LES ',I4,' PRESS',                #F
     +          ' COMME FONCTIONS INTERPRETEES (OUI-NON) ?')            #F
 3210 FORMAT(' --  VOULEZ VOUS DONNER LES ',I4,' DIRECT',               #F
     +          ' COMME FONCTIONS INTERPRETEES (OUI-NON) ?')            #F
  331 FORMAT(' ** JOINDRE A L''EXECUTION LA FONCTION PRESS POUR',       #F
     +          ' DECRIRE LA PRESSION SUR LES',I4,' FACES ')            #F
 3310 FORMAT(' ** JOINDRE A L''EXECUTION LA FONCTION DIRECT POUR',      #F
     +          ' DECRIRE LA DIRECTION DES FIBRES DES',I4,              #F
     +          ' SOUS-DOMAINES  ')                                     #F
  500 FORMAT(A,T41,'$ NOM GENERIQUE DES FICHIERS')                      #F
  501 FORMAT(2I6,T41,'$ TYPE ET MODE DU CALCUL')                        #F
  502 FORMAT(I6,T41,'$ IEAXI')                                          #F
  503 FORMAT(3I6,T41,'$ NITER NIT MODE')                                #F
  504 FORMAT(G15.7,T41,'$ EPSICH')                                      #F
  505 FORMAT(I6,T41,'$ NBRE DE CTES ELASTIQUES HORS E1')                #F
  506 FORMAT(2G15.7,T41,'$ E2' )                                        #F
  507 FORMAT(2G15.7,T41,'$ AA (XISO=0)OU E3 (XISO=1)')                  #F
  508 FORMAT(2G15.7,T41,'$ XISO')                                       #F
  531 FORMAT(G15.7,T41,'$ RR')                                          #F
  532 FORMAT(G15.7,T41,'$ E1 POUR LE SD',I6)                            #F
  533 FORMAT(I6,T31,'$NOMBRE DE FACES SOUMISES A PRESSION')             #F
  534 FORMAT(I6,T21,'$ NO DE LA',I4,'FACE SOUMISE A PRESS')             #F
 5330 FORMAT(I6,T31,'$NOMBRE DE SOUS-DOMAINES ANISOTROPES')             #F
 5340 FORMAT(I6,T21,'$ NO DU',I4,'SOUS-DOMAINE ANISOTROPE')             #F
  535 FORMAT(G15.7,T41,'$ PENAL')                                       #F
  536 FORMAT(I6,T41,'$ ICONT')                                          #F
  640 FORMAT(I6,T41,'$ 1 SI  FONCTIONS INTERPRETEES ')                  #F
C
      END
