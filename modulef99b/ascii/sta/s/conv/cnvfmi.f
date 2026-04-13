      SUBROUTINE CNVFMI(M,NOMFIC)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE COFORC ET
C  ---                                      COMILI DANS CET ORDRE !
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE     INRIA 84
C  ....................................................................
      CHARACTER*3 NOMT,NOMSP*6,NOMSD*4,OUINON*4,NOMREF*8
      CHARACTER*72 NOMFIC,NOMFIS
      LOGICAL ITEST,ISORT
      DIMENSION IBUF(9),M(*),NUM(8,20)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ NTITRE(20),NN2(2),NOMCRE(6),IFIL(2),IMPLEC,INILEC,
     +                FILLER
C  ....................................................................
      WRITE (IMPRIM,100)
C
C    NOM
C    ---
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
      CALL SAVDAT(NFDATA,NOMFIC)
      WRITE(NFDATA,800) ( NTITRE(J),J=1,17)
C
    1 WRITE (IMPRIM,120)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IDET = 0
      IF ( ITEST ) IDET = 1
C
      IF ( IDET .EQ. 1 ) THEN
         WRITE (IMPRIM,130)
         WRITE (IMPRIM,140)
      END IF
      WRITE (IMPRIM,145)
      CALL LIBCAR(NOMFIC)
      CALL LECTU2(1,NIFORC,NTFORC)
      WRITE (NFDATA,810) NOMFIC,'FORC',NIFORC,NTFORC
      IF ( IDET .EQ. 1 ) WRITE (IMPRIM,150)
      WRITE (IMPRIM,155)
      CALL LIBCAR(NOMFIC)
      CALL LECTU2(1,NIMILI,NTMILI)
      WRITE (NFDATA,810) NOMFIC,'MILI',NIMILI,NTMILI
C
C    POUR COFORC
C    -----------
C    ------  INITIALISATION  ------
      NDIM   = 0
      IEMILI = 0
      NOMT   = 'FOR'
      NOMSP  = 'FORCE '
      NOMSD  = 'FORC'
      WRITE (IMPRIM,160)
      IF ( IDET .EQ. 1 ) WRITE (IMPRIM,170)
      WRITE (NFDATA,820)
C    ------ TABLEAUX ASSOCIES ?  ------
      IF ( NTFORC .NE. 0 ) THEN
         CALL LITAB(NTFORC,NFDATA,NOMSD,NRET)
      END IF
      IF ( IDET .EQ. 1 ) WRITE (IMPRIM,190)
      WRITE (IMPRIM,200)
      CALL LIBENT(NDSM)
      WRITE(NFDATA,840) NDSM
    2 CONTINUE
C    ------  PARTIE COMMUNE A COFORC ET COMILI  ------
      DO 3 J=1,8
           IBUF(J) = 0
           DO 3 K=1,20
              NUM(J,K) = 0
    3 CONTINUE
C
      IF ( IEMILI .EQ. 1 ) THEN
         IF ( NTMILI .NE. 0 ) THEN
            CALL LITAB(NTMILI,NFDATA,NOMSD,NRET)
         END IF
      END IF
C     ------ SUITE DES INFORMATIONS  ------
      WRITE (IMPRIM,210)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      IF ( ITEST ) THEN
C     ------  PAR NUMERO  ------
         IF ( IDET .EQ. 1 ) WRITE (IMPRIM,220)
         WRITE (IMPRIM,230)
         CALL LECTU3(1,NDIM,NDSD,NBFR)
         NBRE = NDSD
         IF ( NDIM .EQ. 3 ) THEN
            NBRE = NBFR
            DO 5 J=1,NDSD
    4          WRITE (IMPRIM,240) J
               CALL LIBMAJ(OUINON)
               CALL REPONS(OUINON,ITEST,ISORT)
               IF ( ISORT ) GO TO 4
               IF ( ITEST ) THEN
                  IBUF(1) = IBUF(1) + 1
                  NUM(1,IBUF(1)) = J
               END IF
    5       CONTINUE
         END IF
         IF ( NDIM .GE. 2 ) THEN
            DO 7 J=1,NBRE
    6          IF ( NDIM .EQ. 3 ) THEN
                   WRITE (IMPRIM,241) J
                                  ELSE
                   WRITE (IMPRIM,242) J
               END IF
               CALL LIBMAJ(OUINON)
               CALL REPONS(OUINON,ITEST,ISORT)
               IF ( ISORT ) GO TO 6
               IF ( ITEST ) THEN
                  IBUF(2) = IBUF(2) + 1
                  NUM(2,IBUF(2)) = J
               END IF
    7       CONTINUE
         END IF
         IF ( NDIM .EQ. 3 ) THEN
    8       WRITE (IMPRIM,270)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 8
            IF ( .NOT. ITEST ) GO TO 14
         END IF
         DO 10 J=1,NBFR
    9       WRITE (IMPRIM,243) J
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 9
            IF ( ITEST ) THEN
               IBUF(3) = IBUF(3) + 1
               NUM(3,IBUF(3)) = J
            END IF
   10    CONTINUE
         IF ( NDIM .EQ. 2 ) THEN
   81       WRITE (IMPRIM,270)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 81
            IF ( .NOT. ITEST ) GO TO 14
         END IF
         DO 12 J=1,NBFR
   11       WRITE (IMPRIM,244) J
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 11
            IF ( ITEST ) THEN
               IBUF(4) = IBUF(4) + 1
               NUM(4,IBUF(4)) = J
            END IF
   12    CONTINUE
      END IF
C    ------  PAR ELEMENT  ------
   13  WRITE (IMPRIM,300)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 13
      IF ( ITEST ) THEN
         IF ( NDIM .EQ. 0 ) THEN
            IF ( IDET .EQ. 1 ) WRITE (IMPRIM,305)
            WRITE (IMPRIM,310)
            CALL LIBENT(NDIM)
         END IF
         IF ( NDIM .EQ. 3 ) THEN
             IF ( IDET .EQ. 1 ) WRITE (IMPRIM,320)
             WRITE (IMPRIM,330) NOMT,NOMT,NOMT,NOMT
             CALL LECTU4(1,IBUF(5),IBUF(6),IBUF(7),IBUF(8))
                            ELSE
             IF ( IDET .EQ. 1 ) WRITE (IMPRIM,340)
             WRITE (IMPRIM,350) NOMT,NOMT,NOMT
             CALL LECTU3(1,IBUF(6),IBUF(7),IBUF(8))
         END IF
      END IF
C    ------ REPORT DE CE DESCRIPTIF GENERAL ( FOR2(*) OU MIL2(*) )  ----
   14 CONTINUE
      WRITE(NFDATA,850) (IBUF(J),J=1,8)
C
C    DESCRIPTION POINTS PAR POINTS DE CES DONNEES
C    --------------- TABLEAU , SP , ISOTROPIE ... ETC
      DO 16 K=1,8
C           ------  IBUF(K) = FOR2(K)  OU  MIL2(K)  ------
         IF ( IBUF(K) .NE. 0 ) THEN
            DO 15 J=1,IBUF(K)
               IF ( IDET .EQ. 1 ) THEN
                  IF ( NDIM .EQ. 3 ) THEN
                  IF ( K .EQ. 1 ) WRITE (IMPRIM,360) NUM(K,J)
                  IF ( K .EQ. 2 ) WRITE (IMPRIM,362) NUM(K,J)
                     IF ( K .EQ. 5 ) WRITE (IMPRIM,380)
                     IF ( K .EQ. 6 ) WRITE (IMPRIM,390)
                  ELSE IF ( NDIM .EQ. 2 ) THEN
                  IF ( K .EQ. 2 ) WRITE (IMPRIM,362) NUM(K,J)
                     IF ( K .EQ. 6 ) WRITE (IMPRIM,410)
                  END IF
                  IF ( K .EQ. 3 ) WRITE (IMPRIM,363) NUM(K,J)
                  IF ( K .EQ. 4 ) WRITE (IMPRIM,364) NUM(K,J)
                  IF ( K .EQ. 7 ) WRITE (IMPRIM,440)
                  IF ( K .EQ. 8 ) WRITE (IMPRIM,450)
                  WRITE (IMPRIM,460) NOMSP
               END IF
               IF ( NDIM .EQ. 3 ) THEN
                  IF ( K .EQ. 1 )  NOMREF = 'VOLUME  '
                  IF ( K .EQ. 2 )  NOMREF = 'SURFACE '
                  IF ( K .EQ. 5 )  NOMREF = 'VOLUME  '
                  IF ( K .EQ. 6 )  NOMREF = 'SURFACE '
               ELSE IF ( NDIM .EQ. 2 ) THEN
                  IF ( K .EQ. 2 )  NOMREF = 'SURFACE '
                  IF ( K .EQ. 6 )  NOMREF = 'SURFACE '
               END IF
               IF ( K .EQ. 3 ) NOMREF = 'LIGNE   '
               IF ( K .EQ. 4 ) NOMREF = 'POINT   '
               IF ( K .EQ. 7 ) NOMREF = 'LIGNE   '
               IF ( K .EQ. 8 ) NOMREF = 'POINT   '
               NFRO = 0
               IF ( K .GT. 4 ) THEN
                  IF ( K .EQ. 5  .AND.  NDIM .EQ. 3 ) THEN
                     WRITE (IMPRIM,465) NOMREF
                     CALL LECTU3(1,NOSD,NOPT,ITRAIT)
                  ELSE IF ( K .EQ. 6  .AND.  NDIM .EQ. 2 ) THEN
                     WRITE (IMPRIM,465) NOMREF
                     CALL LECTU3(1,NOSD,NOPT,ITRAIT)
                  ELSE
                     WRITE (IMPRIM,470) NOMREF
                     CALL LECTU4(1,NOSD,NFRO,NOPT,ITRAIT)
                  END IF
                               ELSE
                  NOSD = NUM(K,J)
                  WRITE (IMPRIM,480) NOMREF,NOSD
                  CALL LECTU2(1,NOPT,ITRAIT)
               END IF
               WRITE (NFDATA,860) NOSD,NFRO,NOPT,ITRAIT
               IF ( ITRAIT .EQ. 1 ) THEN
                   IF ( IDET .EQ. 1 ) WRITE (IMPRIM,490)
                   WRITE (IMPRIM,500)
                   CALL LECTU1(4,NAME)
                   CALL LIBENT(IADR)
                   WRITE (NFDATA,870) NAME,IADR
               ELSE IF ( ITRAIT .EQ. 2 ) THEN
                   IF ( IDET .EQ. 1 ) WRITE (IMPRIM,510) NOMSP,NOMSP
                   WRITE (IMPRIM,520)
                   CALL LECTU2(1,LOPT,IADR)
                   WRITE (NFDATA,880) LOPT,IADR
               ELSE
                   LOPT = 0
                   WRITE (NFDATA,880) LOPT,LOPT
               END IF
   15       CONTINUE
         END IF
   16 CONTINUE
C
      IF ( IEMILI .EQ. 1 ) THEN
         NOMFIC = NOMFIS
         CLOSE(NFDATA)
         RETURN
      END IF
C
C    POUR COMILI
C    -----------
      WRITE (IMPRIM,180)
      IF ( IDET .EQ. 1 ) WRITE (IMPRIM,170)
      WRITE (NFDATA,830)
      IEMILI = 1
      NOMT   = 'MIL'
      NOMSP  = 'MILIEU'
      NOMSD  = 'MILI'
      GO TO 2
C
C 100 FORMAT(1X,50('*')/' CONVERSATIONAL DATA CREATION FOR COFORC AND', #GB
C    +       ' COMILI'/1X,50('*'),/)                                    #GB
C 800 FORMAT('''',17A4,'''')                                            #GB
C 120 FORMAT(' --  HELP (YES-NO) ?')                                    #GB
C 130 FORMAT(/' ** CREATION OF 2 DATA STRUCTURES : FORC ET MILI'/       #GB
C    +        '    FORC : DESCRIPTION OF THE FORCES'/                   #GB
C    +        '    MILI : MATERIAL DESCRIPTION'/)                       #GB
C 140 FORMAT(' FILE NAME OF THE OUTPUT D.S. FORC   (A) NOMFIC',/,       #GB
C    +       ' ITS LEVEL                           (I) NIFORC',/,       #GB
C    +       ' NUMBER OF ASSOCIATED TABLES         (I) NTFORC')         #GB
C 145 FORMAT(' -- NOMFIC (FORC)  NIFORC NTFORC ?')                      #GB
C 810 FORMAT(1X,A,T40,'$ FILE NAME OF THE D.S. ',A4,/,2I6,T40,          #GB
C    +      '$ ITS LEVEL AND NUMBER OF ASSOCIATED TABLES ')             #GB
C 150 FORMAT(' DITTO FOR THE OUTPUT D.S. MILI          ')               #GB
C 155 FORMAT(' -- NOMFIC (MILI)  NIMILI NTMILI ?')                      #GB
C 160 FORMAT(/' ** WE WILL DESCRIBE THE MANNER IN WHICH TO ENTER THE    #GB
C    +    '/  '    DATA NECESSARY TO CALCULATE THE RHS VECTOR(S)'/)     #GB
C 170 FORMAT(/' ** THE DATA MUST BE ENTERED ( FOR THELAS ) BY :'/       #GB
C    +        '    --  SUB-DOMAIN OR REFERENCE NUMBER'/                 #GB
C    +        '    --  OR ELEMENT NUMBER '/                             #GB
C    +        ' ** IT MUST BE ENTERED ACCORDING TO THE PROBLEM BY :'/   #GB
C    +        '    -- DENSITY 3D : VOLUMETRIC DATA '/                   #GB
C    +        '    -- DENSITY 2D : SURFACE     ''  '/                   #GB
C    +        '    -- DENSITY 1D : LINEAR      ''  '/                   #GB
C    +        '    -- BY POINT   : POINTWISE   ''  '/                   #GB
C    +        ' ** IN EACH FOR IT MUST BE GIVEN BY :'/                  #GB
C    +        '    -- TABLE OF VALUES'/                                 #GB
C    +        '    -- GENERAL SUBROUTINE ( MILIEU OR FORCE )'/          #GB
C    +        '    -- USER SUBROUTINE'/                                 #GB
C    +        ' ** BROCHURES '' CALCULUS OF ELEMENT ARRAYS '''/         #GB
C    +        '              '' CARD TECHNIQUES '''/)                   #GB
C 820 FORMAT(' $  DATA CORRESPONDING TO THE D.S. FORC  $')              #GB
C 180 FORMAT(/' ** DATA DESCRIPTION FOR THE MATRI(X)(CES) '/)           #GB
C 830 FORMAT(' $  DATA CORRESPONDING TO THE D.S. MILI  $')              #GB
C 110 FORMAT(' --  NAME OF FILE TO CREATE (A) ? ')                      #GB
C 190 FORMAT(' NUMBER OF LOAD CASES (OR RHS VECTORS) (I) NDSM')         #GB
C 200 FORMAT(' -- NDSM ?')                                              #GB
C 840 FORMAT(I6,T41,'$ NDSM ')                                          #GB
C 210 FORMAT(' -- PROCESSING BY GROUP  (SUB-DOMAIN OR REFERENCE ',      #GB
C    +        'NUMBERS) (YES-NO) ?')                                    #GB
C 220 FORMAT(' SPACE DIMENSION                      (I) NDIM',/,        #GB
C    +       ' TOTAL NUMBER OF SUB-DOMAINS          (I) NDSD',/,        #GB
C    +       ' TOTAL NUMBER OF REFERENCES           (I) NBFR')          #GB
C 230 FORMAT(' -- NDIM NDSD NBFR ?')                                    #GB
C 240 FORMAT(' DATA VOLUMETRIC',2X,'S-D : ',I6,' (YES-NO) ?')           #GB
C 241 FORMAT(' SURFACE DATA',2X,'REFERENCE : ',I6,' (YES-NO) ?')        #GB
C 242 FORMAT(' SURFACE DATA',2X,'S-D : ',I6,' (YES-NO) ?')              #GB
C 243 FORMAT(' DATA LINEAR',2X,'REFERENCE : ',I6,' (YES-NO) ?')         #GB
C 244 FORMAT(' DATA POINTWISE',2X,'REFERENCE : ',I6,' (YES-NO) ?')      #GB
C 270 FORMAT(' OTHER INFORMATION  (YES-NO) ?')                          #GB
C 300 FORMAT(' -- PROCESSING BY ELEMENT (YES-NO) ?')                    #GB
C 850 FORMAT(8I6)                                                       #GB
C 305 FORMAT(' SPACE DIMENSION                      (I) NDIM')          #GB
C 310 FORMAT(' -- NDIM ?')                                              #GB
C 320 FORMAT(' NUMBER OF ELEMENTS AFFECTED BY'/                         #GB
C    +       '   VOLUMETRIC  SURFACE  LINEAR  POINTWISE    '            #GB
C    +       ,'    DATA ')                                              #GB
C 330 FORMAT(' -- ',A,'2(5) ',A,'2(6) ',A,'2(7) ',A,'2(8) ?')           #GB
C 340 FORMAT(' NUMBER OF ELEMENTS AFFECTED BY',/,                       #GB
C    +       '   SURFACE  LINEAR  POINTWISE        DATA ')              #GB
C 350 FORMAT(' -- ',A,'2(6) ',A,'2(7) ',A,'2(8) ?')                     #GB
C 360 FORMAT(' ** DESCRIPTION OF VOLUMES  OF NUMBER : ',I6)             #GB
C 362 FORMAT(' ** DESCRIPTION OF SURFACES OF NUMBER : ',I6)             #GB
C 363 FORMAT(' ** DESCRIPTION OF LINES    OF NUMBER : ',I6)             #GB
C 364 FORMAT(' ** DESCRIPTION OF POINTS   OF NUMBER : ',I6)             #GB
C 380 FORMAT(' ** DESCRIPTION OF VOLUMES ( PER ELEMENT )  :'/           #GB
C    +       '    ELEMENT NUMBER                             (I) NOSD') #GB
C 390 FORMAT(' ** DESCRIPTION OF THE SURFACES ( PER ELEMENT ) :'/       #GB
C    +       '    ELEMENT NUMBER                             (I) NOSD'/ #GB
C    +       '    NUMBER OF THE FACE CONCERNED ( SEE NOPO )  (I) NFRO') #GB
C 410 FORMAT(' ** DESCRIPTION OF THE SURFACES ( PER ELEMENT ) :'/       #GB
C    +       '    ELEMENT NUMBER                             (I) NOSD') #GB
C 440 FORMAT(' ** DESCRIPTION OF THE LINES ( PER ELEMENT )    :'/       #GB
C    +       '    ELEMENT NUMBER                             (I) NOSD'/ #GB
C    +       '    NUMBER OF THE EDGE CONCERNED ( SEE NOPO )  (I) NFRO') #GB
C 450 FORMAT(' ** DESCRIPTION OF THE POINTS ( PER ELEMENT )    :'/      #GB
C    +       '    ELEMENT NUMBER                             (I) NOSD'/ #GB
C    +       '    NUMBER OF THE NODE CONCERNED (SEE NOPO )   (I) NFRO') #GB
C 460 FORMAT('    MATERIALS ISOTROPIC (>0) OR NOT (<0)       (I) NOPT'/ #GB
C    +     '    DATA ENTERED BY :                          (I) ITRAIT'/ #GB
C    +'     TABLE  --  SUBROUTINE ',A,'  --  USER SUBROUTINE'/          #GB
C    +'        1             2                        3')               #GB
C 465 FORMAT(' -- NOSD NOPT ITRAIT ( ',A,' ( ELEMENT ) ) ?')            #GB
C 470 FORMAT(' -- NOSD NFRO NOPT ITRAIT ( ',A,' ( ELEMENT ) ) ?')       #GB
C 480 FORMAT(' -- NOPT ITRAIT ( ',A,' REFERENCE : ',I6,' ) ?')          #GB
C 860 FORMAT(4I6,T41,'$ NOSD NFRO NOPT ITRAIT ')                        #GB
C 490 FORMAT(' NAME OF TABLE FOR THIS CASE             (A) NTABL'/      #GB
C    +       ' RETURN ADDRESS  (1)                     (I) IADR'/       #GB
C    +       ' ** PROVIDE THIS TABLE AT THE EXECUTION OF THELAS'/       #GB
C    +  '    THIS TABLE CAN BE ASSOCIATED WITH THE D.S. MILI, FORC ',   #GB
C    +       'OR TAE'/)                                                 #GB
C 500 FORMAT(' -- NTABL IADR ?')                                        #GB
C 870 FORMAT(A4,I6,T41,'$ NTABL IADR ')                                 #GB
C 510 FORMAT(' OPTION IN SP ',A,' FOR THIS CASE        (I) LOPT'/       #GB
C    +       ' ADDRESS IN THE TABLE OF THE SP AT THE BEGINNING ',       #GB
C    +       '(1) (I) IADR'/                                            #GB
C    +       ' ** WRITE THE SP ',A,' AND LINK IT WITH THELAS '/)        #GB
C 520 FORMAT(' -- LOPT IADR ?')                                         #GB
C 880 FORMAT(2I6,T41,'$ LOPT IADR ')                                    #GB
C
  100 FORMAT(1X,40('*')/' CREATION DES DONNEES DE COFORC ET COMILI'/    #F
     +       1X,40('*'),/)                                              #F
  800 FORMAT('''',17A4,'''')                                            #F
  120 FORMAT(' --  DES DETAILS (OUI-NON) ?')                            #F
  130 FORMAT(/' ** CREATION DES 2 STRUCTURES DE DONNEES : FORC ET MILI'/#F
     +        '    FORC : DESCRIPTION DES EFFORTS'/                     #F
     +        '    MILI : DESCRIPTION DES MATERIAUX'/)                  #F
  140 FORMAT(' NOM DU FICHIER S.D.S FORC           (A) NOMFIC',/,       #F
     +       ' SON NIVEAU                          (I) NIFORC',/,       #F
     +       ' NOMBRE DE TABLEAU ASSOCIE           (I) NTFORC')         #F
  145 FORMAT(' -- NOMFIC (FORC)  NIFORC NTFORC ?')                      #F
  810 FORMAT(1X,A,T40,'$ NOM DU FICHIER DE LA S.D ',A4,/,2I6,T40,       #F
     +      '$ SON NIVEAU ET NB DE SES TAB. ASSOCIES ')                 #F
  150 FORMAT(' IDEM POUR LA S.D.S MILI          ')                      #F
  155 FORMAT(' -- NOMFIC (MILI)  NIMILI NTMILI ?')                      #F
  160 FORMAT(/' ** ON VA DECRIRE LA MANIERE DONT SERONT FOURNIES LES DON#F
     +NEES'/  '    NECESSAIRES AU CALCUL DU (DES) SECOND(S) MEMBRE(S)'/)#F
  170 FORMAT(/' ** LES DONNEES SERONT FOURNIES ( POUR THELAS ) PAR :'/  #F
     +        '    --  NUMEROS DE SOUS DOMAINE OU DE REFERENCE'/        #F
     +        '    --  OU NUMEROS D''ELEMENT '/                         #F
     +        ' ** ELLES SERONT FOURNIES SELON LE PROBLEME PAR :'/      #F
     +        '    -- DENSITE 3D : DONNEES DITES VOLUMIQUES '/          #F
     +        '    -- DENSITE 2D : ''       ''     SURFACIQUES'/        #F
     +        '    -- DENSITE 1D : ''       ''     LINEIQUES'/          #F
     +        '    -- PAR POINT  : ''       ''     PONCTUELLES'/        #F
     +        ' ** POUR CHAQUE CAS ELLES SERONT FOURNIES PAR :'/        #F
     +        '    -- TABLEAU DE VALEUR'/                               #F
     +        '    -- SOUS-PROGRAMME GENERAL ( MILIEU OU FORCE )'/      #F
     +        '    -- SOUS-PROGRAMME UTILISATEUR'/                      #F
     +        ' ** BROCHURES '' CALCULS DES TABLEAUX ELEMENTAIRES '''/  #F
     +        '              '' FICHES TECHNIQUES '''/)                 #F
  820 FORMAT(' $  DONNEES RELATIVES A LA S.D. FORC  $')                 #F
  180 FORMAT(/' ** DESCRIPTION DES DONNEES POUR LA(LES) MATRICE(S) '/)  #F
  830 FORMAT(' $  DONNEES RELATIVES A LA S.D. MILI  $')                 #F
  110 FORMAT(' --  NOM DU FICHIER A CREER (A) ? ')                      #F
  190 FORMAT(' NOMBRE DE CAS DE CHARGE ( OU SECONDS MEMBRES ) (I) NDSM')#F
  200 FORMAT(' -- NDSM ?')                                              #F
  840 FORMAT(I6,T41,'$ NDSM ')                                          #F
  210 FORMAT(' -- TRAITEMENT PAR LOT  ( NUMEROS DE SD OU REFERENCE )',  #F
     +       ' (OUI-NON) ?')                                            #F
  220 FORMAT(' DIMENSION DE L''ESPACE                (I) NDIM',/,       #F
     +       ' NOMBRE TOTAL DE SOUS-DOMAINES        (I) NDSD',/,        #F
     +       ' NOMBRE TOTAL DE REFERENCE            (I) NBFR')          #F
  230 FORMAT(' -- NDIM NDSD NBFR ?')                                    #F
  240 FORMAT(' DONNEES VOLUMIQUES',2X,'S-D : ',I6,' (OUI-NON) ?')       #F
  241 FORMAT(' DONNEES SURFACIQUES',2X,'REFERENCE : ',I6,' (OUI-NON) ?')#F
  242 FORMAT(' DONNEES SURFACIQUES',2X,'S-D : ',I6,' (OUI-NON) ?')      #F
  243 FORMAT(' DONNEES LINEIQUES',2X,'REFERENCE : ',I6,' (OUI-NON) ?')  #F
  244 FORMAT(' DONNEES PONCTUELLES',2X,'REFERENCE : ',I6,' (OUI-NON) ?')#F
  270 FORMAT(' AUTRES INFORMATIONS  (OUI-NON) ?')                       #F
  300 FORMAT(' -- TRAITEMENT PAR ELEMENTS (OUI-NON) ?')                 #F
  850 FORMAT(8I6)                                                       #F
  305 FORMAT(' DIMENSION DE L''ESPACE          (I) NDIM')               #F
  310 FORMAT(' -- NDIM ?')                                              #F
  320 FORMAT(' NOMBRE D''ELEMENTS CONCERNES PAR LES DONNEES'/           #F
     +       '   VOLUMIQUES  SURFACIQUES  LINEIQUES  PONCTUELLES ')     #F
  330 FORMAT(' -- ',A,'2(5) ',A,'2(6) ',A,'2(7) ',A,'2(8) ?')           #F
  340 FORMAT(' NOMBRE D''ELEMENTS CONCERNES PAR LES DONNEES',/,         #F
     +       '   SURFACIQUES  LINEIQUES  PONCTUELLES ')                 #F
  350 FORMAT(' -- ',A,'2(6) ',A,'2(7) ',A,'2(8) ?')                     #F
  360 FORMAT(' ** DESCRIPTION DES VOLUMES DE NUMERO : ',I6)             #F
  362 FORMAT(' ** DESCRIPTION DES SURFACES DE NUMERO : ',I6)            #F
  363 FORMAT(' ** DESCRIPTION DES LIGNES   DE NUMERO : ',I6)            #F
  364 FORMAT(' ** DESCRIPTION DES POINTS   DE NUMERO : ',I6)            #F
  380 FORMAT(' ** DESCRIPTION DES  VOLUMES ( PAR ELEMENT )  :'/         #F
     +       '    NUMERO DE L''ELEMENT                        (I) NOSD')#F
  390 FORMAT(' ** DESCRIPTION DES  SURFACES ( PAR ELEMENT ) :'/         #F
     +       '    NUMERO DE L''ELEMENT                        (I) NOSD'/#F
     +       '    NUMERO DE LA FACE CONCERNEE ( CF NOPO )    (I) NFRO') #F
  410 FORMAT(' ** DESCRIPTION DES  SURFACES ( PAR ELEMENT ) :'/         #F
     +       '    NUMERO DE L''ELEMENT                        (I) NOSD')#F
  440 FORMAT(' ** DESCRIPTION DES LIGNES ( PAR ELEMENT )    :'/         #F
     +       '    NUMERO DE L''ELEMENT                        (I) NOSD'/#F
     +       '    NUMERO DE L''ARETE CONCERNEE ( CF NOPO )    (I) NFRO')#F
  450 FORMAT(' ** DESCRIPTION DES POINTS ( PAR ELEMENT )    :'/         #F
     +       '    NUMERO DE L''ELEMENT                        (I) NOSD'/#F
     +       '    NUMERO DU NOEUD CONCERNE (CF NOPO )        (I) NFRO') #F
  460 FORMAT('    MATERIAU ISOTROPE (>0) OU NON (<0)         (I) NOPT'/ #F
     +  '    DONNEES FOURNIES PAR :                     (I) ITRAIT'/    #F
     +'     TABLEAU  --  SOUS PROGRAMME ',A,'  --  SOUS PROGRAMME ',    #F
     +'UTILISATEUR'/                                                    #F
     +'        1                        2                          3')  #F
  465 FORMAT(' -- NOSD NOPT ITRAIT ( ',A,' ( ELEMENT ) ) ?')            #F
  470 FORMAT(' -- NOSD NFRO NOPT ITRAIT ( ',A,' ( ELEMENT ) ) ?')       #F
  480 FORMAT(' -- NOPT ITRAIT ( ',A,' REFERENCE : ',I6,' ) ?')          #F
  860 FORMAT(4I6,T41,'$ NOSD NFRO NOPT ITRAIT ')                        #F
  490 FORMAT(' NOM DU TABLEAU POUR CE CAS             (A) NTABL'/       #F
     +       ' ADRESSE DE RETOUR  (1)                 (I) IADR'/        #F
     +       ' ** FOURNIR CE TABLEAU A L''EXECUTION DE THELAS'/         #F
     +  '    CE TABLEAU PEUT ETRE ASSOCIE A LA S.D. MILI, FORC OU TAE'/)#F
  500 FORMAT(' -- NTABL IADR ?')                                        #F
  870 FORMAT(A4,I6,T41,'$ NTABL IADR ')                                 #F
  510 FORMAT(' OPTION DANS LE SP ',A,' POUR CE CAS       (I) LOPT'/     #F
     +       ' ADRESSE DANS LE TABLEAU DU SP DU DEBUT (1) (I) IADR'/    #F
     +       ' ** ECRIRE LE SP ',A,' LE LIE  : THELAS L''UTILISERA '/)  #F
  520 FORMAT(' -- LOPT IADR ?')                                         #F
  880 FORMAT(2I6,T41,'$ LOPT IADR ')                                    #F
C
      END
