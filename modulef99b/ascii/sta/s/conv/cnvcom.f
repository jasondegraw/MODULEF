      SUBROUTINE CNVCOM(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE COMACO
C  ---    ( COMAXX => COMACW ==> CNVCOM + COMACO )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1984
C  ...................................................................
      CHARACTER*4 CHAR4
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC,NOMFIS,OUINON*4,NOM2*4,NOMBIB*4
      LOGICAL ITEST,ISORT
      DIMENSION ICODEL(100),NOSDC(100),NOSC(100),NOLC(100),M(*)
C
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT(NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DU MODULE COMACO  = >  S.D. MAIL ET COOR
C  ----------------------------------------------
   50 WRITE (IMPRIM,130)
      CALL LIBENT(NDIM)
      IF ( NDIM .GT. 3 ) GO TO 50
      LCOU = 0
      IF ( NDIM .EQ. 2 ) THEN
   51    WRITE (IMPRIM,340)
         CALL LIBMAJ(OUINON)
         IF ( OUINON(1:1) .EQ. '?' ) THEN
            WRITE (IMPRIM,1340)
            GO TO 51
         END IF
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 51
         IF ( ITEST ) THEN
            LCOU = 1
            WRITE (NFDATA,501) LCOU
            CALL FUNCIN(.TRUE.,NFDATA)
         ELSE
            WRITE (NFDATA,501) LCOU
         END IF
      ELSE
         WRITE (NFDATA,501) LCOU
      END IF
      WRITE (IMPRIM,140)
      CALL LIBENT(NDSD)
      IF ( NDIM .EQ. 3 ) THEN
         WRITE (IMPRIM,150)
         CALL LIBENT(NBSDC)
         WRITE (NFDATA,500) NDIM,NDSD,NBSDC
         IF ( NBSDC .EQ. 0 ) GO TO 2
         DO 1 J=1,NBSDC
            WRITE (IMPRIM,160) J
            CALL LIBENT(NOSDC(J))
    1    CONTINUE
         WRITE (NFDATA,505) (NOSDC(J),J=1,NBSDC)
    2    CONTINUE
      ELSE
         NBSDC = 0
         WRITE (NFDATA,500) NDIM,NDSD,NBSDC
      END IF
      WRITE (IMPRIM,170)
      CALL LIBENT(NNR)
      NBSC = 0
      IF ( NDIM .EQ. 2 ) GO TO 4
      WRITE (IMPRIM,180)
      CALL LIBENT(NBSC)
      WRITE (NFDATA,510) NNR,NBSC
      IF ( NBSC .EQ. 0 ) GO TO 4
      DO 3 J=1,NBSC
         WRITE (IMPRIM,190) J
         CALL LIBENT(NOSC(J))
    3 CONTINUE
      WRITE (NFDATA,515) (NOSC(J),J=1,NBSC)
    4 CONTINUE
      WRITE (IMPRIM,200)
      CALL LIBENT(NBLC)
      WRITE (NFDATA,520) NNR,NBLC
      IF ( NBLC .EQ. 0 ) GO TO 6
      DO 5 J=1,NBLC
         WRITE (IMPRIM,210) J
         CALL LIBENT(NOLC(J))
    5 CONTINUE
      WRITE (NFDATA,525) (NOLC(J),J=1,NBLC)
    6 CONTINUE
C
C  ENTREE DES DONNEES PAR LA BIBLIOTHEQUE
C  --------------------------------------
      WRITE (IMPRIM,220)
C     ------ IDTECA   = 0  ------
   61 WRITE (IMPRIM,230)
      CALL LIBMAJ(OUINON)
      IF ( OUINON(1:1) .EQ. '?') THEN
         IOPT = 1
         CALL CNVCO1(M,IOPT,OUINON,NDIM,IRET)
         GO TO 61
      ELSE
         WRITE (NFDATA,530) OUINON
         NOMBIB = OUINON
      END IF
      I = 0
C
      ICOUR = NBSDC + NBLC
      IF ( NDIM .EQ. 3 ) ICOUR = NBSDC + NBSC
      NTYPC = 0
C
      DO 13 N=1,NDSD
    7    CONTINUE
         WRITE (IMPRIM,240) N
         CALL LIBENT(NTYED)
         IF ( NTYED .EQ. 0 ) THEN
            WRITE (IMPRIM,250)
            GO TO 7
         END IF
         I = I + 1
         ICODEL(I) = NTYED
         II = I + 1
         DO 8 J=1,NTYED
   81       WRITE (IMPRIM,260)
            CALL LIBMAJ(OUINON)
            IF ( OUINON(1:1) .EQ. '?' ) THEN
               IOPT = 2
               CALL CNVCO1(M,IOPT,NOMBIB,NDIM,IRET)
               IF ( IRET .EQ. 1 ) THEN
               END IF
               GO TO 81
            ELSE
               CALL LIBMAJ(NOM2)
            END IF
            I = I + 1
            ICODEL(I) = ICHAR4(OUINON)
            I = I + 1
            ICODEL(I) = ICHAR4(NOM2)
    8    CONTINUE
         WRITE (NFDATA,535) NTYED,N
         WRITE (NFDATA,540) (ICODEL(J),J=II,II+2*NTYED-1)
    9    CONTINUE
         NTYEC = 100
         IF ( ICOUR .EQ. 0 ) THEN
            NTYEC = 0
   91     CONTINUE
            WRITE (IMPRIM,280)
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 91
            IF ( ITEST ) NTYEC = 100
         END IF
         IF ( NTYEC .EQ. 100 ) THEN
            WRITE (IMPRIM,270) N
            CALL LIBENT(NTYEC)
         END IF
         I = I + 1
         ICODEL(I) = NTYEC
         II = I + 1
         WRITE (NFDATA,545) NTYEC,N
         IF ( NTYEC .EQ. 0 ) GO TO 12
         DO 10 J=1,NTYEC
            NTYPC = NTYPC + 1
   92       WRITE (IMPRIM,290)
            CALL LIBMAJ(OUINON)
            IF ( OUINON(1:1) .EQ. '?' ) THEN
               IOPT = 3
               CALL CNVCO1(M,IOPT,NOMBIB,NDIM,IRET)
               IF ( IRET .EQ. 1 ) THEN
               END IF
               GO TO 92
            ELSE
               CALL LIBMAJ(NOM2)
            END IF
            I = I + 1
            ICODEL(I) = ICHAR4(OUINON)
            I = I + 1
            ICODEL(I) = ICHAR4(NOM2)
   10    CONTINUE
         WRITE (NFDATA,550) (ICODEL(J),J=II,II+2*NTYEC-1)
   12    CONTINUE
   13 CONTINUE
      IF ( NTYPC .EQ. 0  .AND.  ICOUR .NE. 0 ) THEN
         WRITE (IMPRIM,251)
         STOP
      END IF
C
C    LES FICHIERS ( NOM ET NIVEAU )
C    ------------------------------
      WRITE (IMPRIM,115)
      CALL LIBCAR(NOMFIC)
      NINOPO = 0
      WRITE (NFDATA,560) NOMFIC,NINOPO,'NOPO'
      WRITE (IMPRIM,120)
      CALL LIBCAR(NOMFIC)
      NIMAIL = 0
      WRITE (NFDATA,560) NOMFIC,NIMAIL,'MAIL'
      WRITE (IMPRIM,125)
      CALL LIBCAR(NOMFIC)
      NICOOR = 0
      WRITE (NFDATA,560) NOMFIC,NICOOR,'COOR'
C
C    LES TABLEAUX ASSOCIES
C    ---------------------
   14 WRITE (IMPRIM,310)
      CALLLIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 14
      NTMAIL = 0
      NTCOOR = 0
      IF ( ITEST ) THEN
         WRITE (IMPRIM,320)
         CALL LECTU2(1,NTMAIL,NTCOOR)
         WRITE (NFDATA,565) NTMAIL,NTCOOR
         IF ( NTMAIL .NE. 0 ) CALL LITAB(NTMAIL,NFDATA,'MAIL',NRET)
         IF ( NTCOOR .NE. 0 ) CALL LITAB(NTCOOR,NFDATA,'COOR',NRET)
                   ELSE
         WRITE (NFDATA,565) NTMAIL,NTCOOR
      END IF
C
      NOMFIC = NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION OF COMACO'        #GB
C    +,/,79('*'),/)                                                     #GB
C 110 FORMAT(' -- NAME OF FILE TO CREATE ?')                            #GB
C 115 FORMAT(' -- FILE NAME OF THE INPUT D.S. NOPO ?')                  #GB
C 120 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. MAIL ?')                 #GB
C 125 FORMAT(' -- FILE NAME OF THE OUTPUT D.S. COOR ?')                 #GB
C 130 FORMAT(' -- SPACE DIMENSION ?')                                   #GB
C 140 FORMAT(' -- NUMBER OF SUB-DOMAINS ?')                             #GB
C 150 FORMAT(' -- NUMBER OF CURVED SUB-DOMAINS ?')                      #GB
C 160 FORMAT(' -- NUMBER OF THE CURVED SUB-DOMAIN : ',I3,' ?')          #GB
C 170 FORMAT(' -- NUMBER OF REFERENCE NUMBERS ?')                       #GB
C 180 FORMAT(' -- NUMBER OF CURVED SURFACES ?')                         #GB
C 190 FORMAT(' -- NUMBER OF THE CURVED SURFACE: ',I3,' ?')              #GB
C 200 FORMAT(' -- NUMBER OF CURVED LINES ?')                            #GB
C 210 FORMAT(' -- NUMBER OF THE CURVED LINE : ',I3,' ?')                #GB
C 220 FORMAT(' ** CALL THE ELEMENT LIBRARY ( IDTECA=0 ) **')            #GB
C 230 FORMAT(' -- LIBRARY NAME ( NAME IN A4 OR ? ) ?')                  #GB
C 240 FORMAT(' -- NUMBER OF STRAIGHT ELEMENT TYPES IN THE SUB-DOMAIN:'  #GB
C    +       ,I3,' ?')                                                  #GB
C 250 FORMAT(' ** ATTENTION THE CURVED ELEMENTS MUST BE ',              #GB
C    +          'DESCRIBED HERE ',/,12X,'AS FOR THE '                   #GB
C    +          ,'STRAIGHT ELEMENTS **')                                #GB
C 251 FORMAT(' %% INCOMPATIBILITY BETWEEN NTYEC AND THE ''CURVES'' ',   #GB
C    +          ' TO PROCESS',/,12X,'STOP **')                          #GB
C 260 FORMAT(' -- NAME OF THE STRAIGHT ELEMENT ( IN A4,1X,A4 OR ? ) ?') #GB
C 270 FORMAT(' -- NUMBER OF CURVED ELEMENT TYPES IN THE SUB-DOMAIN :'   #GB
C    +    ,I3,' ?')                                                     #GB
C 280 FORMAT(' -- ARE THERE CURVED ELEMENTS (YES-NO) ?')                #GB
C 290 FORMAT(' -- NAME OF THE CURVED ELEMENT ( IN A4,1X,A4 OR ? ) ?')   #GB
C 310 FORMAT(' -- ARE THERE TABLES TO ASSOCIATE (YES-NO) ?')            #GB
C 320 FORMAT(' -- NUMBER OF TABLE ASSOCIATED WITH THE D.S. MAIL AND'    #GB
C    + ,' WITH THE D.S. COOR ( 2 VALUES ) ?')                           #GB
C 340 FORMAT(' -- ARE YOU USING INTERPRETED FUNCTIONS (YES-NO-?) ?')    #GB
C1340 FORMAT(' ** IF THERE ARE ANY BOUNDARIES DEFINED BY CURVES'/       #GB
C    +       '    ( SEE APNOPO ) '/                                     #GB
C    +       '    AND IF THE FINITE ELEMENTS USED ARE CURVED : '/       #GB
C    +       '    -- ENTER THESE CURVES HERE '/                         #GB
C    +  '    VIA THE FUNCTION FFRONT OR INTERPRETED FUNCTIONS ')        #GB
C 500 FORMAT(3I6,T40,'$ NDIM   NDSD   NBSDC ')                          #GB
C 501 FORMAT(I6,T40,'$ ARE THERE INTERPRETED FUNCTIONS')                #GB
C 505 FORMAT(I6,T40,'$ NUMBERS OF THE SUB-DOMAIN CURVES ')              #GB
C 510 FORMAT(2I6,T40,'$ NNR    NBSC ')                                  #GB
C 515 FORMAT(5I6,T40,'$ NUMBERS OF THE CURVED SURFACES ')               #GB
C 520 FORMAT(2I6,T40,'$ NNR    NBLC ')                                  #GB
C 525 FORMAT(5I6,T40,'$ NUMBERS OF THE CURVED LINES ')                  #GB
C 530 FORMAT(1X,A4,T40,'$ LIBRARY NAME')                                #GB
C 535 FORMAT(I6,T40,'$ NTYED OF SUB-DOMAIN ',I6)                        #GB
C 540 FORMAT(2(1X,A4),T40,'$ THE NAME OF THE STRAIGHT ELEMENTS')        #GB
C 545 FORMAT(I6,T40,'$ NTYEC OF SUB-DOMAIN ',I6)                        #GB
C 550 FORMAT(2(1X,A4),T40,'$ THE NAME OF THE CURVED ELEMENTS')          #GB
C 560 FORMAT(1X,A,T40,'$ FILE NAME'/                                    #GB
C    +      1X,I6,T40,'$     AND LEVEL OF THE D.S. ',A)                 #GB
C 565 FORMAT(2I6,T40,'$ NTMAIL  NTCOOR')                                #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE COMAC#F
     +O',/,79('*'),/)                                                   #F
  110 FORMAT(' -- NOM DU FICHIER DE COMMANDES A CREER ?')               #F
  115 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. NOPO ?')                  #F
  120 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. MAIL ?')                  #F
  125 FORMAT(' -- NOM DU FICHIER DE LA S.D.S. COOR ?')                  #F
  130 FORMAT(' -- DIMENSION DE L'' ESPACE ?')                           #F
  140 FORMAT(' -- NOMBRE DE SOUS-DOMAINES ?')                           #F
  150 FORMAT(' -- NOMBRE DE SOUS-DOMAINES COURBES ?')                   #F
  160 FORMAT(' -- NUMERO DU SOUS-DOMAINE COURBE : ',I3,' ?')            #F
  170 FORMAT(' -- NOMBRE DE NUMEROS DE REFERENCE ?')                    #F
  180 FORMAT(' -- NOMBRE DE SURFACES COURBES ?')                        #F
  190 FORMAT(' -- NUMERO DE LA SURFACE COURBE : ',I3,' ?')              #F
  200 FORMAT(' -- NOMBRE DE LIGNES COURBES ?')                          #F
  210 FORMAT(' -- NUMERO DE LA LIGNE COURBE : ',I3,' ?')                #F
  220 FORMAT(' ** APPEL DE LA BIBLIOTHEQUE D ELEMENTS ( IDTECA=0 ) **') #F
  230 FORMAT(' -- NOM DE LA BIBLIOTHEQUE ( NOM EN A4 OU ? ) ?')         #F
  240 FORMAT(' -- NOMBRE DE TYPES D ELEMENTS DROITS DU SOUS-DOMAINE :'  #F
     +       ,I3,' ?')                                                  #F
  250 FORMAT(' ** ATTENTION LES ELEMENTS COURBES DOIVENT ETRE ',        #F
     +          'DECRITS ICI ',/,12X,'EN TEMPS QU''ELEMENTS DROITS **') #F
  251 FORMAT(' %% INCOMPATIBILITE ENTRE NTYEC ET LES ''COURBES'' A',    #F
     +          ' TRAITER',/,12X,'STOP **')                             #F
  260 FORMAT(' -- NOM DE L'' ELEMENT ( EN A4,1X,A4 OU ? ) DROIT ?')     #F
  270 FORMAT(' -- NOMBRE DE TYPES D ELEMENTS COURBES DU SOUS-DOMAINE :' #F
     +    ,I3,' ?')                                                     #F
  280 FORMAT(' -- Y A T''IL DES ELEMENTS COURBES ( OUI-NON ) ?')        #F
  290 FORMAT(' -- NOM DE L'' ELEMENT ( EN A4,1X,A4 OU ? ) COURBE ?')    #F
  310 FORMAT(' -- Y A T''IL DES TABLEAUX A ASSOCIER  (OUI-NON) ?')      #F
  320 FORMAT(' -- NOMBRE DE TABLEAUX A ASSOCIER A LA SD MAIL PUIS A LA' #F
     + ,' SD COOR ( 2 VALEURS ) ?')                                     #F
  340 FORMAT(' -- UTILISER LES FONCTIONS INTERPRETEES (OUI-NON-?) ?')   #F
 1340 FORMAT(' ** SI IL Y A DES FRONTIERES DEFINIES PAR DES COURBES'/   #F
     +       '    ( CF APNOPO ) '/                                      #F
     +       '    ET SI LES ELEMENTS FINIS UTILISES SONT COURBES '/     #F
     +       '    -- IL FAUT METTRE ICI CES COURBES :'/                 #F
     +     '    VIA LA FUNCTION FFRONT OU DES FONCTIONS INTERPRETEES ') #F
  500 FORMAT(3I6,T40,'$ NDIM   NDSD   NBSDC ')                          #F
  501 FORMAT(I6,T40,'$ Y A T IL DES FONCTIONS INTERPRETEES')            #F
  505 FORMAT(I6,T40,'$ NUMEROS DES SD COURBES ')                        #F
  510 FORMAT(2I6,T40,'$ NNR    NBSC ')                                  #F
  515 FORMAT(5I6,T40,'$ NUMEROS DES SURFACES COURBES ')                 #F
  520 FORMAT(2I6,T40,'$ NNR    NBLC ')                                  #F
  525 FORMAT(5I6,T40,'$ NUMEROS DES LIGNES COURBES ')                   #F
  530 FORMAT(1X,A4,T40,'$ NOM DE LA BIBLIOTHEQUE')                      #F
  535 FORMAT(I6,T40,'$ NTYED DU SD ',I6)                                #F
  540 FORMAT(2(1X,A4),T40,'$ LE NOM DES ELEMENTS DROITS')               #F
  545 FORMAT(I6,T40,'$ NTYEC DU SD ',I6)                                #F
  550 FORMAT(2(1X,A4),T40,'$ LE NOM DES ELEMENTS COURBES')              #F
  560 FORMAT(1X,A,T40,'$ NOM DU FICHIER'/                               #F
     +      1X,I6,T40,'$     ET NIVEAU DE LA SD ',A)                    #F
  565 FORMAT(2I6,T40,'$ NTMAIL  NTCOOR')                                #F
C
      END
