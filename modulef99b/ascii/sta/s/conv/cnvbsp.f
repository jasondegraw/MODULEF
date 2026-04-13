      SUBROUTINE CNVBSP(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CREATION CONVERSATIONNELLE DU FICHIER DE DONNEES DU MODULE
C ---  BSPLIN.
C
C PARAMETRE D'ENTREE:
C ------------------
C  M = SUPER-TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, MAI-87.
C ....................................................................
      CHARACTER NOMFIC*32,CTITRE*20,KK*2,OUINON*4,NUMALP*1,NOM*4,
     +          EQUATI*62,KK1*2
      LOGICAL ITEST,ISORT
      DOUBLE PRECISION VAL
      DIMENSION M(*),NZNOPO(19)
C
C INITIALISATION
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,1000)
C OUVERTURE DU FICHIER DE DONNEES
      NESS = 0
    1 CONTINUE
      NESS = NESS+1
      WRITE(IMPRIM,1010)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT(NFDATA)
      CALL OUVRIR(NFDATA,NOMFIC,' ',0,IOSTAT)
      IF (IOSTAT.NE.0.AND.NESS.LT.3) GOTO 1
      IF (IOSTAT.NE.0.AND.NESS.GE.3) RETURN
C TITRE DU TRAVAIL
    2 CONTINUE
      WRITE(IMPRIM,1020)
      CALL LIBMAJ(CTITRE)
      WRITE(NFDATA,2000) CTITRE
C NOM DU FICHIER DE LA S.D. COOR(BSPLIN)
      WRITE(IMPRIM,1011)
      WRITE(IMPRIM,1030)
      CALL LIBCAR(NOMFIC)
      IF (NOMFIC(1:2).EQ.'MC') THEN
       WRITE(IMPRIM,1040)
       CALL LIBENT(NICOOR)
      ELSE
       NICOOR = 0
      ENDIF
      WRITE(NFDATA,2010) NOMFIC
      WRITE(NFDATA,2022) NICOOR
C TYPE DE PROBLEME
    3 CONTINUE
      WRITE(IMPRIM,1050)
      CALL LIBENT(NCTP)
      IF (NCTP.NE.1.AND.NCTP.NE.2) THEN
       WRITE(KK,'(I2)') NCTP
       WRITE(IMPRIM,1060) 'NCTP = '//KK
       GOTO 3
      ENDIF
      WRITE(NFDATA,2020) NCTP,'NCTP'
C DIMENSION DU DOMAINE
    4 CONTINUE
      WRITE(IMPRIM,1070)
      CALL LIBENT(NDD)
      IF (NDD.NE.1.AND.NDD.NE.2) THEN
       WRITE(KK,'(I2)') NDD
       WRITE(IMPRIM,1060) 'NDD = '//KK
       GOTO 4
      ENDIF
      WRITE(NFDATA,2020) NDD,'NDD'
C NOMBRE DE FONCTIONS A TRAITER
    5 CONTINUE
      WRITE(IMPRIM,1080)
      CALL LIBENT(NFT)
      IF (NFT.LT.1) THEN
       WRITE(KK,'(I2)') NFT
       WRITE(IMPRIM,1060) 'NFT = '//KK
       GOTO 5
      ENDIF
      WRITE(NFDATA,2020) NFT,'NFT'
C MODIFICATION DES VALEURS
    6 CONTINUE
      WRITE(IMPRIM,1090)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GOTO 6
      IF (ITEST) THEN
       DO 7 I=1,6
        BACKSPACE NFDATA
    7  CONTINUE
       GOTO 2
      ENDIF
C COORDONNEES DES SOMMETS DU DOMAINE DE DEFINITION
      WRITE(IMPRIM,1100)
      IF (NDD.EQ.1) THEN
       WRITE(IMPRIM,1110)
      ELSE
       WRITE(IMPRIM,1120)
      ENDIF
    8 CONTINUE
      WRITE(IMPRIM,1130)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GOTO 8
C COORDONNEES CALCULEES A PARTIR D'UNE S.D. NOPO
      IF (ITEST) THEN
       WRITE(IMPRIM,1012)
       WRITE(IMPRIM,1140)
       CALL LIBCAR(NOMFIC)
       IF (NOMFIC(1:2).EQ.'MC') THEN
        WRITE(IMPRIM,1041)
        CALL LIBENT(NINOPO)
        CALL TROUVE(IT,'NO'//NUMALP(NINOPO)//'%',IA,L,NUMC,M)
        IF (IA.EQ.0.OR.L.NE.19) THEN
         WRITE(KK,'(I2)') NINOPO
         WRITE(IMPRIM,1060) 'NINOPO = '//KK
         GOTO 8
        ENDIF
        NFNOPO = 0
        WRITE(IMPRIM,1150) NUMALP(NINOPO)
       ELSE
        CALL TRUNIT(NFNOPO)
        CALL OUVRIR(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0,IOSTAT)
        IF (IOSTAT.NE.0) THEN
         WRITE(IMPRIM,1060) 'NONOPO = '//NOMFIC
         GOTO 8
        ENDIF
        NINOPO = 0
       ENDIF
       CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,NNOPO,IANOPO)
       IF (NFNOPO.NE.0) CLOSE(NFNOPO)
       CALL BSPNOP(NCE,M,M,NZNOPO,NDD,X1,X2,Y1,Y2)
       IF (NCE.EQ.1) GOTO 8
       WRITE(IMPRIM,1160)
       WRITE(IMPRIM,1170) 'X1 = ',X1,'X2 = ',X2
       IF (NDD.EQ.2) WRITE(IMPRIM,1170) 'Y1 = ',Y1,'Y2 = ',Y2
C COORDONNEES FOURNIES A LA MAIN
      ELSE
       IF (NCTP.EQ.2) THEN
        WRITE(IMPRIM,1180)
        WRITE(IMPRIM,1012)
        WRITE(IMPRIM,1141)
        CALL LIBCAR(NOMFIC)
        IF (NOMFIC(1:2).EQ.'MC') THEN
         WRITE(IMPRIM,1041)
         CALL LIBENT(NINOPO)
        ELSE
         NINOPO = 0
        ENDIF
       ENDIF
    9  CONTINUE
       IF (NDD.EQ.1) THEN
   10   CONTINUE
        WRITE(IMPRIM,1190)
        CALL LIBRSP(X1)
        CALL LIBRSP(X2)
        IF (X1.GE.X2) THEN
         WRITE(IMPRIM,1061)
         GOTO 10
        ENDIF
       ELSE
   11   CONTINUE
        WRITE(IMPRIM,1191)
        CALL LIBRSP(X1)
        CALL LIBRSP(Y1)
        WRITE(IMPRIM,1192)
        CALL LIBRSP(X2)
        CALL LIBRSP(Y2)
        IF (X1.GE.X2.OR.Y1.GE.Y2) THEN
         WRITE(IMPRIM,1062)
         GOTO 11
        ENDIF
       ENDIF
   12  CONTINUE
       WRITE(IMPRIM,1091)
       CALL LIBMAJ(OUINON)
       CALL REPONS(OUINON,ITEST,ISORT)
       IF (ISORT) GOTO 12
       IF (ITEST) GOTO 9
      ENDIF
C ECRITURE SUR LE FICHIER DE DONNEES
      IF (NCTP.EQ.1) THEN
       WRITE(NFDATA,2030) X1,X2
       IF (NDD.EQ.2) WRITE(NFDATA,2031) Y1,Y2
      ELSE
       WRITE(NFDATA,2011) NOMFIC
       WRITE(NFDATA,2021) NINOPO
      ENDIF
C BOUCLE SUR LES FONCTIONS A TRAITER
      DO 13 NF=1,NFT
       WRITE(IMPRIM,1200) NUMALP(NF)
C NOM DE LA FONCTION
   14  CONTINUE
       WRITE(IMPRIM,1210)
       CALL LIBMAJ(NOM)
C ORDRE DES FONCTIONS DE BASE
   15  CONTINUE
       IF (NDD.EQ.1) THEN
        WRITE(IMPRIM,1220)
       ELSE
        WRITE(IMPRIM,1221)
       ENDIF
       CALL LIBENT(KX)
       IF (KX.LT.1) THEN
        WRITE(KK,'(I2)') KX
        WRITE(IMPRIM,1060) 'KX'//NUMALP(NF)//' = '//KK
        GOTO 15
       ENDIF
       IF (NDD.EQ.2) THEN
   16   CONTINUE
        WRITE(IMPRIM,1222)
        CALL LIBENT(KY)
        IF (KY.LT.1) THEN
         WRITE(KK,'(I2)') KY
         WRITE(IMPRIM,1060) 'KY'//NUMALP(NF)//' = '//KK
         GOTO 16
        ENDIF
       ENDIF
C NOMBRE DE POINTS D'INTERPOLATION
   17  CONTINUE
       IF (NDD.EQ.1) THEN
        WRITE(IMPRIM,1230)
       ELSE
        WRITE(IMPRIM,1231)
       ENDIF
       CALL LIBENT(NX)
       IF (NX.LT.KX) THEN
        WRITE(KK,'(I2)') NX
        WRITE(IMPRIM,1060) 'NX'//NUMALP(NF)//' = '//KK
        GOTO 17
       ENDIF
       IF (NDD.EQ.2) THEN
   18   CONTINUE
        WRITE(IMPRIM,1232)
        CALL LIBENT(NY)
        IF (NY.LT.KY) THEN
         WRITE(KK,'(I2)') NY
         WRITE(IMPRIM,1060) 'NY'//NUMALP(NF)//' = '//KK
         GOTO 18
        ENDIF
       ENDIF
C MODIFICATION DES VALEURS
   19  CONTINUE
       WRITE (IMPRIM,1092)
       CALL LIBMAJ(OUINON)
       CALL REPONS(OUINON,ITEST,ISORT)
       IF (ISORT) GOTO 19
       IF (ITEST) GOTO 14
       WRITE(NFDATA,2013) NOM,NUMALP(NF)
       WRITE(NFDATA,2020) KX,'KX'//NUMALP(NF)
       WRITE(NFDATA,2020) NX,'NX'//NUMALP(NF)
       IF (NDD.EQ.2) THEN
        WRITE(NFDATA,2020) KY,'KY'//NUMALP(NF)
        WRITE(NFDATA,2020) NY,'NY'//NUMALP(NF)
       ENDIF
C COORDONNEES DES POINTS D''INTERPOLATION
       WRITE(IMPRIM,1240)
       CALL CNVBS1('X'//NUMALP(NF),NX,X1,X2,NFDATA)
       IF (NDD.EQ.2) CALL CNVBS1('Y'//NUMALP(NF),NY,Y1,Y2,NFDATA)
C VALEURS DE L'INTERPOLATION
       WRITE(IMPRIM,1250)
C NUMERO D'OPTION POUR LA FONCTION INTERPOLEE
   20  CONTINUE
       WRITE(IMPRIM,1260) NDD
       CALL LIBENT(NOFI)
       WRITE(NFDATA,2020) NOFI,'NOFI'//NUMALP(NF)
C FONCTION CONSTANTE SUR TOUT LE DOMAINE
       IF (NOFI.EQ.1) THEN
   21   CONTINUE
        WRITE(IMPRIM,1271)
        CALL LIBRDP(VAL)
   22   CONTINUE
        WRITE(IMPRIM,1093)
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,ITEST,ISORT)
        IF (ISORT) GOTO 22
        IF (ITEST) GOTO 21
        WRITE(NFDATA,2041) VAL,NOM
C FONCTION DONNEE PAR FONCTION INTERPRETEE
       ELSEIF (NOFI.EQ.2) THEN
   23   CONTINUE
        IF (NDD.EQ.1) THEN
         WRITE(IMPRIM,1280) NOM//'(X)',62
         WRITE(IMPRIM,1290)
        ELSE
         WRITE(IMPRIM,1280) NOM//'(X,Y)',60
         WRITE(IMPRIM,1300)
        ENDIF
        CALL LIBMAJ(EQUATI)
   24   CONTINUE
        IF (NDD.EQ.1) THEN
         WRITE(IMPRIM,1094) NOM
        ELSE
         WRITE(IMPRIM,1095) NOM
        ENDIF
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,ITEST,ISORT)
        IF (ISORT) GOTO 24
        IF (ITEST) GOTO 23
        IF (NDD.EQ.1) THEN
         WRITE(NFDATA,2050) NOM//'(X) = '//EQUATI
        ELSE
         WRITE(NFDATA,2050) NOM//'(X,Y) = '//EQUATI
        ENDIF
C FONCTION DONNEE PAR SUBROUTINE
       ELSEIF (NOFI.EQ.3) THEN
        IF (NDD.EQ.1) THEN
         WRITE(IMPRIM,1310) NDD,NUMALP(NF),'X',NUMALP(NF),NOM
        ELSE
         WRITE(IMPRIM,1310) NDD,NUMALP(NF),'X,Y',NUMALP(NF),NOM
        ENDIF
   25   CONTINUE
        WRITE(IMPRIM,1320) NOM
        CALL LIBENT(NR)
   26   CONTINUE
        WRITE(IMPRIM,1096) NUMALP(NF)
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,ITEST,ISORT)
        IF (ISORT) GOTO 26
        IF (ITEST) GOTO 25
        WRITE(NFDATA,2020) NR,'NR'//NUMALP(NF)
C VALEURS DE LA FONCTION FOURNIS A LA MAIN
       ELSEIF (NOFI.EQ.4) THEN
        IF (NDD.EQ.1) NY = 1
   27   CONTINUE
        WRITE(IMPRIM,1330) NX*NY
        DO 28 I=1,NX
         WRITE(KK,'(I2)') I
         DO 28 J=1,NY
          IF (NDD.EQ.1) THEN
           WRITE(IMPRIM,1270) NOM//'(TAUX'//NUMALP(NF)//'('//KK//'))'
          ELSE
           WRITE(KK1,'(I2)') J
           WRITE(IMPRIM,1270) NOM//'(TAUX'//NUMALP(NF)//'('//KK//
     +                        '),TAUY'//NUMALP(NF)//'('//KK1//'))'
          ENDIF
           CALL LIBRDP(VAL)
           IF (NDD.EQ.1) THEN
            WRITE(NFDATA,2040) VAL,NOM//'(TAUX'//NUMALP(NF)//'('//KK//
     +                         '))'
           ELSE
            WRITE(NFDATA,2040) VAL,NOM//'(TAUX'//NUMALP(NF)//'('//KK//
     +                         '),TAUY'//NUMALP(NF)//'('//KK1//'))'
          ENDIF
   28   CONTINUE
   30   CONTINUE
        WRITE(IMPRIM,1097) NOM
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,ITEST,ISORT)
        IF (ISORT) GOTO 30
        IF (ITEST) THEN
         DO 31 I=1,NX*NY
          BACKSPACE NFDATA
   31    CONTINUE
         GOTO 27
        ENDIF
C ERREUR DANS NOFI
       ELSE
        WRITE(KK,'(I2)') NOFI
        WRITE(IMPRIM,1060) 'NOFI'//NUMALP(NF)//' = '//KK
        BACKSPACE NFDATA
        GOTO 20
       ENDIF
   13 CONTINUE
C FERMETURE DU FICHIER DES DONNEES
      CLOSE(NFDATA)
      WRITE(IMPRIM,1340)
C
C1000 FORMAT(/1X,63('*')/' **  CONVERSATIONAL CREATION OF THE DATA ',   #GB
C    +       'OF MODULE BSPLIN.  **'/1X,63('*')/)                       #GB
C1010 FORMAT(' -- NAME OF FILE TO CREATE ?')                            #GB
C1011 FORMAT(' -- FILE NAME OF D.S. COOR(BSPLIN) TO CREATE ?')          #GB
C1012 FORMAT(' -- FILE NAME OF D.S. NOPO ?')                            #GB
C1020 FORMAT(/' **  GENERAL DATA.  **'//' -- JOB TITLE ?')              #GB
C1030 FORMAT(4X,'(TYPE ''MC'' IF NOT SAVING ON FILE)')                  #GB
C1040 FORMAT(' -- LEVEL OF THE D.S. COOR(BSPLIN) TO CREATE '            #GB
C    +     ,'(EIN CENTRAL MEMORY!!) ?')                                 #GB
C1041 FORMAT(' -- LEVEL OF THE S.D. NOPO (IN CENTRAL MEMORY!!) ?')      #GB
C1050 FORMAT(' -- TYPE OF PROBLEM ?'/                                   #GB
C    +       4X,'1 = APPROXIMATION OF FUNCTIONS'/                       #GB
C    +       4X,'2 = APPROXIMATION AND RELATION NOPO/BSPLIN')           #GB
C1060 FORMAT(' %% ERROR CNVBSP; RESPONSE INCORRECT: ',A)                #GB
C1061 FORMAT(' %% ERROR CNVBSP; RESPONSE INCORRECT: ',                  #GB
C    +       'VERIFY X1<X2')                                            #GB
C1062 FORMAT(' %% ERROR CNVBSP; RESPONSE INCORRECT: ',                  #GB
C    +       'VERIFY X1<X2 AND Y1<Y2')                                  #GB
C1070 FORMAT(' -- DIMENSION OF DOMAIN ?'/                               #GB
C    +       4X,'1 = FUNCTION DEFINED ON THE X-AXIS'/                   #GB
C    +       4X,'2 = FUNCTION DEFINED IN THE XY-PLAIN')                 #GB
C1080 FORMAT(' -- NUMBER OF FUNCTIONS TO PROCESS ?')                    #GB
C1090 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE GENERAL DATA',          #GB
C    +      ' (YES-NO) ?')                                              #GB
C1091 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE COORDINATE VALUES'      #GB
C    +      ,' (YES-NO) ?')                                             #GB
C1092 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE INTERPOLATION'          #GB
C    +       ,' CHARACTERISTICS (YES-NO) ?')                            #GB
C1093 FORMAT(/' -- VWOULD YOU LIKE TO MODIFY THE CONSTANT VALUE '       #GB
C    +       ,'(YES-NO) ?')                                             #GB
C1094 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE FUNCTION ',A,'(X) ',    #GB
C    +       '(YES-NO) ?')                                              #GB
C1095 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE FUNCTION ',A,'(X,Y)'    #GB
C    +      ,' (YES-NO) ?')                                             #GB
C1096 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE VALUE OF NR',A,         #GB
C    +      ' (YES-NO) ?')                                              #GB
C1097 FORMAT(/' -- WOULD YOU LIKE TO MODIFY THE VALUES OF ',A,          #GB
C    +       ' (YES-NO) ?')                                             #GB
C1100 FORMAT(/' **  COORDINATES OF THE VERTICES OF THE DEFINED DOMAIN.',#GB
C    +       '  **')                                                    #GB
C1110 FORMAT(/' ** THE DOMAIN MUST BE A SEGMENT ON THE X-AXIS, WITH ',  #GB
C    +       'COORDINATES:'//6X,'(X1,0) |',20('-'),'| (X2,0)'/)         #GB
C1120 FORMAT(/' **THE DOMAIN MUST BE A RECTANGLE IN THE XY-PLAIN ',     #GB
C    +       'PARALLEL TO THE AXES,'/4X,'OF COORDINATES:'//6X,'(X1,Y2)',#GB
C    +       2X,19('_'),2X,'(X2,Y2)',4(/14X,'|',19X,'|')/14X,'|',       #GB
C    +       19('_'),'|'/6X,'(X1,Y1)',23X,'(X2,Y1)'/)                   #GB
C1130 FORMAT(' -- DOES A D.S. NOPO EXIST CONTAINING THE MESH OF ',      #GB
C    +       'THE DOMAIN (YES-NO) ?')                                   #GB
C1140 FORMAT(4X,'(TYPE ''MC'' IF IT IS IN CENTRAL MEMORY)')             #GB
C1141 FORMAT(4X,'(TYPE ''MC'' IF IT WILL BE IN CENTRAL MEMORY)')        #GB
C1150 FORMAT(' ** ATTENTION: WHEN EXECUTING MODULE BSPLIN,'/            #GB
C    +       4X,'THE D.S. NOPO MUST BE IN C.M. WITH THE LEVEL ',A)      #GB
C1160 FORMAT(' ** THE COORDINATES OF THE VERTICES OF THE DOMAIN ARE ',  #GB
C    +       'THE FOLLOWING:')                                          #GB
C1170 FORMAT(4X,A,E15.8,T35,A,E15.8)                                    #GB
C1180 FORMAT(' ** ATTENTION: THE D.S. NOPO MUST EXIST AT THE ',         #GB
C    +       'EXECUTION OF MODULE BSPLIN')                              #GB
C1190 FORMAT(' -- COORDINATE VALUES: X1 ET X2 ?')                       #GB
C1191 FORMAT(' -- COORDINATE VALUES: X1 ET Y1 -POINT ',                 #GB
C    +      'BOTTOM-LEFT- ?')                                           #GB
C1192 FORMAT(' -- COORDINATE VALUES: X2 ET Y2 -POINT ',                 #GB
C    +       'TOP-RIGHT- ?')                                            #GB
C1200 FORMAT(/' **  DESCRIPTION OF THE FUNCTION NUMBER: ',A,'.  **')    #GB
C1210 FORMAT(/' ** CHARACTERISTICS OF THE INTERPOLATION'//              #GB
C    +       ' -- FUNCTION NAME ?')                                     #GB
C1220 FORMAT(' -- ORDER OF THE B-SPLINES BASIS FUNCTIONS    ?')         #GB
C1221 FORMAT(' -- ORDER OF THE B-SPLINES BASIS FUNCTIONS IN THE '       #GB
C    +       ,'DIRECTION X ?')                                          #GB
C1222 FORMAT(' -- ORDER OF THE B-SPLINES BASIS FUNCTIONS IN THE '       #GB
C    +        ,'DIRECTION Y ?')                                         #GB
C1230 FORMAT(' -- NUMBER OF INTERPOLATION POINTS   ?')                  #GB
C1231 FORMAT(' -- UMBER OF INTERPOLATION POINTS IN ',                   #GB
C    +      'DIRECTION X ?')                                            #GB
C1232 FORMAT(' --UMBER OF INTERPOLATION POINTS IN ',                    #GB
C    +      'DIRECTION Y ?')                                            #GB
C1240 FORMAT(/' ** COORDINATES OF INTERPOLATION POINTS ')               #GB
C1250 FORMAT(/' ** VALUES OF THE FUNCTION AT THE INTERPOLATION POINTS') #GB
C1260 FORMAT(/' -- OPTION FOR THE DEFINITION OF THE FUNCTION ?'/        #GB
C    +       4X,'1 = CONSTANT THROUGHOUT THE DOMAIN'/                   #GB
C    +       4X,'2 = GIVEN BY INTERPRETATION FUNCTION'/                 #GB
C    +       4X,'3 = GEVEN BY DOUBLE PRECISION FUNCTION DEFFO',I1/      #GB
C    +       4X,'4 = VALUES ENETERED MANUALLY')                         #GB
C1270 FORMAT(' -- VALUE OF ',A,' ?')                                    #GB
C1271 FORMAT(' -- VALUE OF THE CONSTANT ?')                             #GB
C1280 FORMAT(' -- EXPRESSION OF ',A,' ENDING WITH ; (',I2,' ',          #GB
C    +       'CHARACTERS MAXIMUM) ?')                                   #GB
C1290 FORMAT(4X,'(EXAMPLE:  2*X+3;  OR  ''2 * X + 3 ;''  )')            #GB
C1300 FORMAT(4X,'(EXAMPLE:  X*Y-2*Y;  OR  ''X * Y - 2 * Y ;''  )')      #GB
C1310 FORMAT(' ** BEFORE EXECUTION OF MODULE BSPLIN, WRITE THE ',       #GB
C    +       'SUBROUTINE: ',                                            #GB
C    +       /6X,'DOUBLE PRECISION FUNCTION DEFFO',I1,'(NR',            #GB
C    +       A,',',A,')'/4X,'WITH NR',A,' THE REFERENCE NUMBER OF THE', #GB
C    +       ' FUNCTION ',A,' IN THE SUBROUTINE')                       #GB
C1320 FORMAT(' -- REFERENCE NUMBER OFTHE FUNCTION ',A,' ?')             #GB
C1330 FORMAT(' ** THERE ARE ',I4,' INTERPOLATION POINTS')               #GB
C1340 FORMAT(/1X,73('*')/' **  END OF CONVERSATIONAL DATA CREATION ',   #GB
C    +       ' OF MODULE BSPLIN.  **'/1X,73('*'))                       #GB
C                                                                       #GB
C2000 FORMAT('''',A,T70,'''')                                           #GB
C2010 FORMAT(A,T41,'$ NOCOOR (D.S. COOR-BSPLIN)')                       #GB
C2011 FORMAT(A,T41,'$ NONOPO (D.S. NOPO)')                              #GB
C2013 FORMAT(A,T41,'$ NOM',A)                                           #GB
C2020 FORMAT(I6,T41,'$ ',A)                                             #GB
C2021 FORMAT(I6,T41,'$ NINOPO (D.S. NOPO)')                             #GB
C2022 FORMAT(I6,T41,'$ NICOOR (D.S. COOR-BSPLIN)')                      #GB
C2030 FORMAT(1X,E15.8,1X,E15.8,T41,'$ X1 ET X2')                        #GB
C2031 FORMAT(1X,E15.8,1X,E15.8,T41,'$ Y1 ET Y2')                        #GB
C2040 FORMAT(E25.18,T41,'$ ',A)                                         #GB
C2041 FORMAT(E25.18,T41,'$ ',A,'(CONSTANT)')                            #GB
C2050 FORMAT(A)                                                         #GB
C
 1000 FORMAT(/1X,63('*')/' **  CREATION CONVERSATIONELLE DES DONNEES ', #F
     +       'DU MODULE BSPLIN.  **'/1X,63('*')/)                       #F
 1010 FORMAT(' -- NOM DU FICHIER DE DONNEES A CREER ?')                 #F
 1011 FORMAT(' -- NOM DU FICHIER DE LA S.D. COOR(BSPLIN) A CREER ?')    #F
 1012 FORMAT(' -- NOM DU FICHIER DE LA S.D. NOPO ?')                    #F
 1020 FORMAT(/' **  DONNEES GENERALES.  **'//' -- TITRE DU TRAVAIL ?')  #F
 1030 FORMAT(4X,'(TAPER ''MC'' SI PAS DE SAUVEGARDE SUR FICHIER)')      #F
 1040 FORMAT(' -- NIVEAU DE LA S.D. COOR(BSPLIN) A CREER '              #F
     +     ,'(EN MEMOIRE CENTRALE!!) ?')                                #F
 1041 FORMAT(' -- NIVEAU DE LA S.D. NOPO (EN MEMOIRE CENTRALE!!) ?')    #F
 1050 FORMAT(' -- TYPE DE PROBLEME ?'/                                  #F
     +       4X,'1 = APPROXIMATION DE FONCTIONS'/                       #F
     +       4X,'2 = APPROXIMATION ET RELATION NOPO/BSPLIN')            #F
 1060 FORMAT(' %% ERREUR CNVBSP; REPONSE INCORRECTE: ',A)               #F
 1061 FORMAT(' %% ERREUR CNVBSP; REPONSE INCORRECTE: ',                 #F
     +       'ON DOIT VERIFIER X1<X2')                                  #F
 1062 FORMAT(' %% ERREUR CNVBSP; REPONSE INCORRECTE: ',                 #F
     +       'ON DOIT VERIFIER X1<X2 ET Y1<Y2')                         #F
 1070 FORMAT(' -- DIMENSION DU DOMAINE ?'/                              #F
     +       4X,'1 = FONCTION DEFINIE SUR L''AXE X'/                    #F
     +       4X,'2 = FONCTION DEFINIE DANS LE PLAN XY')                 #F
 1080 FORMAT(' -- NOMBRE DE FONCTIONS A TRAITER ?')                     #F
 1090 FORMAT(/' -- VOULEZ-VOUS MODIFIER LES DONNEES GENERALES',         #F
     +      ' (OUI-NON) ?')                                             #F
 1091 FORMAT(/' -- VOULEZ-VOUS MODIFIER LES VALEURS DES COORDONNEES'    #F
     +      ,' (OUI-NON) ?')                                            #F
 1092 FORMAT(/' -- VOULEZ-VOUS MODIFIER LES CARACTERISTIQUES DE'        #F
     +       ,' L''INTERPOLATION (OUI-NON) ?')                          #F
 1093 FORMAT(/' -- VOULEZ-VOUS MODIFIER LA VALEUR DE LA CONSTANTE '     #F
     +       ,'(OUI-NON) ?')                                            #F
 1094 FORMAT(/' -- VOULEZ-VOUS MODIFIER LA FONCTION ',A,'(X) ',         #F
     +       '(OUI-NON) ?')                                             #F
 1095 FORMAT(/' -- VOULEZ-VOUS MODIFIER LA FONCTION ',A,'(X,Y)'         #F
     +      ,' (OUI-NON) ?')                                            #F
 1096 FORMAT(/' -- VOULEZ-VOUS MODIFIER LA VALEUR DE NR',A,             #F
     +      ' (OUI-NON) ?')                                             #F
 1097 FORMAT(/' -- VOULEZ-VOUS MODIFIER LES VALEURS DE ',A,             #F
     +       ' (OUI-NON) ?')                                            #F
 1100 FORMAT(/' **  COORDONNEES DES SOMMETS DU DOMAINE DE DEFINITION.', #F
     +       '  **')                                                    #F
 1110 FORMAT(/' ** LE DOMAINE DOIT ETRE UN SEGMENT SUR L''AXE X, DE ',  #F
     +       'COORDONNEES:'//6X,'(X1,0) |',20('-'),'| (X2,0)'/)         #F
 1120 FORMAT(/' ** LE DOMAINE DOIT ETRE UN RECTANGLE DANS LE PLAN XY ', #F
     +       'PARALLELE AUX AXES,'/4X,'DE COORDONNEES:'//6X,'(X1,Y2)',  #F
     +       2X,19('_'),2X,'(X2,Y2)',4(/14X,'|',19X,'|')/14X,'|',       #F
     +       19('_'),'|'/6X,'(X1,Y1)',23X,'(X2,Y1)'/)                   #F
 1130 FORMAT(' -- EXISTE UNE S.D. NOPO CONTENANT UN MAILLAGE DU ',      #F
     +       'DOMAINE (OUI-NON) ?')                                     #F
 1140 FORMAT(4X,'(TAPER ''MC'' SI ELLE EST EN MEMOIRE CENTRAL)')        #F
 1141 FORMAT(4X,'(TAPER ''MC'' SI ELLE SERA EN MEMOIRE CENTRAL)')       #F
 1150 FORMAT(' ** ATTENTION: LORS DE L''EXECUTION DU MODULE BSPLIN,'/   #F
     +       4X,'LA S.D. NOPO DOIT ETRE EN MC ET AVEC LE NIVEAU ',A)    #F
 1160 FORMAT(' ** LES COORDONNEES DES SOMMETS DU DOMAINE SONT LES ',    #F
     +       'SUIVANTES:')                                              #F
 1170 FORMAT(4X,A,E15.8,T35,A,E15.8)                                    #F
 1180 FORMAT(' ** ATTENTION: LA S.D. NOPO DOIT EXISTER A L''EXECUTION ',#F
     +       'DU MODULE BSPLIN')                                        #F
 1190 FORMAT(' -- VALEURS DES COORDONNEES: X1 ET X2 ?')                 #F
 1191 FORMAT(' -- VALEURS DES COORDONNEES: X1 ET Y1 -POINT ',           #F
     +      'BAS-GAUCHE- ?')                                            #F
 1192 FORMAT(' -- VALEURS DES COORDONNEES: X2 ET Y2 -POINT ',           #F
     +       'HAUT-DROITE- ?')                                          #F
 1200 FORMAT(/' **  DESCRIPTION DE LA FONCTION NUMERO: ',A,'.  **')     #F
 1210 FORMAT(/' ** CARACTERISTIQUES DE L''INTERPOLATION'//              #F
     +       ' -- NOM DE LA FONCTION ?')                                #F
 1220 FORMAT(' -- ORDRE DES FONCTIONS DE BASE B-SPLINES   ?')           #F
 1221 FORMAT(' -- ORDRE DES FONCTIONS DE BASE B-SPLINES SUR LA '        #F
     +       ,'DIRECTION X ?')                                          #F
 1222 FORMAT(' -- ORDRE DES FONCTIONS DE BASE B-SPLINES SUR LA '        #F
     +        ,'DIRECTION Y ?')                                         #F
 1230 FORMAT(' -- NOMBRE DE POINTS D''INTERPOLATION   ?')               #F
 1231 FORMAT(' -- NOMBRE DE POINTS D''INTERPOLATION SUR LA ',           #F
     +      'DIRECTION X ?')                                            #F
 1232 FORMAT(' -- NOMBRE DE POINTS D''INTERPOLATION SUR LA ',           #F
     +      'DIRECTION Y ?')                                            #F
 1240 FORMAT(/' ** COORDONNEES DES POINTS D''INTERPOLATION')            #F
 1250 FORMAT(/' ** VALEURS DE LA FONCTION AUX POINTS D''INTERPOLATION') #F
 1260 FORMAT(/' -- OPTION POUR LA DEFINITION DE LA FONCTION ?'/         #F
     +       4X,'1 = CONSTANTE SUR TOUT LE DOMAINE'/                    #F
     +       4X,'2 = DONNEE PAR FONCTION INTERPRETEE'/                  #F
     +       4X,'3 = DONNEE PAR DOUBLE PRECISION FUNCTION DEFFO',I1/    #F
     +       4X,'4 = VALEURS FOURNIES A LA MAIN')                       #F
 1270 FORMAT(' -- VALEUR DE ',A,' ?')                                   #F
 1271 FORMAT(' -- VALEUR DE LA CONSTANTE ?')                            #F
 1280 FORMAT(' -- EXPRESSION DE ',A,' EN FINISSANT PAR ; (',I2,' ',     #F
     +       'CARACTERES AU PLUS) ?')                                   #F
 1290 FORMAT(4X,'(EXEMPLE:  2*X+3;  OU  ''2 * X + 3 ;''  )')            #F
 1300 FORMAT(4X,'(EXEMPLE:  X*Y-2*Y;  OU  ''X * Y - 2 * Y ;''  )')      #F
 1310 FORMAT(' ** AVANT L''EXECUTION DU MODULE BSPLIN, ECRIRE LE SOUS ',#F
     +       'PROGRAMME:'/6X,'DOUBLE PRECISION FUNCTION DEFFO',I1,'(NR',#F
     +       A,',',A,')'/4X,'AVEC NR',A,' LE NUMERO DE REFERENCE DE LA',#F
     +       ' FONCTION ',A,' DANS LE SOUS PROGRAMME')                  #F
 1320 FORMAT(' -- NUMERO DE REFERENCE DE LA FONCTION ',A,' ?')          #F
 1330 FORMAT(' ** IL Y A ',I4,' POINTS D''INTERPOLATION')               #F
 1340 FORMAT(/1X,73('*')/' **  FIN DE LA CREATION CONVERSATIONELLE DES',#F
     +       ' DONNEES DU MODULE BSPLIN.  **'/1X,73('*'))               #F
                                                                        #F
 2000 FORMAT('''',A,T70,'''')                                           #F
 2010 FORMAT(A,T41,'$ NOCOOR (S.D. COOR-BSPLIN)')                       #F
 2011 FORMAT(A,T41,'$ NONOPO (S.D. NOPO)')                              #F
 2013 FORMAT(A,T41,'$ NOM',A)                                           #F
 2020 FORMAT(I6,T41,'$ ',A)                                             #F
 2021 FORMAT(I6,T41,'$ NINOPO (S.D. NOPO)')                             #F
 2022 FORMAT(I6,T41,'$ NICOOR (S.D. COOR-BSPLIN)')                      #F
 2030 FORMAT(1X,E15.8,1X,E15.8,T41,'$ X1 ET X2')                        #F
 2031 FORMAT(1X,E15.8,1X,E15.8,T41,'$ Y1 ET Y2')                        #F
 2040 FORMAT(E25.18,T41,'$ ',A)                                         #F
 2041 FORMAT(E25.18,T41,'$ ',A,'(CONSTANTE)')                           #F
 2050 FORMAT(A)                                                         #F
C
      END
