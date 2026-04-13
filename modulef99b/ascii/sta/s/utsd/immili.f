      SUBROUTINE IMMILI(M,NFMILI,NIVMIL,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD MILI , CROISSANTE AVEC IMPR
C  ---    FICHIER NFMILI ( OU MC SI 0 ) , NIVEAU NIVMIL
C  ...................................................................
      DIMENSION M(*),NZMILI(34),K(24)
      CHARACTER*20 NOM(6)
      COMMON/ALMILI/NEMILI,NMIL0,IAMIL0,LMIL0,NMIL1,IAMIL1,LMIL1,
     +  NMIL2,IAMIL2,LMIL2,NMIL3,IAMIL3,LMIL3,NMIL4,IAMIL4,LMIL4,
     +  NMIL5,IAMIL5,LMIL5,NMIL6,IAMIL6,LMIL6,NMIL7,IAMIL7,LMIL7,
     +  NMIL8,IAMIL8,LMIL8,NMIL9,IAMIL9,LMIL9,NMILA,IAMILA,LMILA
      EQUIVALENCE(NMIL3,K(1)),(NZMILI(1),NEMILI)
C
      NOM(1) = ' TABLEAU            '
      NOM(2) = ' SUBROUTINE MILIEU  '
      NOM(3) = ' SP. UTILISATEUR    '
      NOM(4) = ' TABLE              '
      NOM(5) = ' SUBROUTINE MILIEU  '
      NOM(6) = ' USER SUBROUTINE    '
C
C  ADRESSAGE ET LECTURE DE LA S.D MILI
C  -----------------------------------
      IF(IMPR.EQ.0) RETURN
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      CALL SDREST(M,'MILI',NFMILI,NIVMIL,NZMILI,34,NCMILI,IACMIL)
      IMPR1 = IABS(IMPR)
C     ---    LES TABLEAUX MIL0 MIL1 ET LES TABLEAUX ASSOCIES   ---
      IF(IMPR1.GE.2) CALL IMTA01(M,M(IAMIL0),M(IAMIL1),IMPR1)
C     ---   LE TABLEAU MIL2   ---
      WRITE (IMPRIM,102) ((M(IAMIL2+4*J-5+I),J=1,2),I=1,4)
C
C  IMPRESSION DES TABLEAUX MIL3 MILA
C  ---------------------------------
      IF(IMPR1.LT.4) RETURN
      DO 1 I=1,8
         IF(M(IAMIL2+I-1).EQ.0) GO TO 1
C
C        LE TITRE DU TABLEAU
C        -------------------
            IF ( I .EQ. 1 ) THEN
               WRITE (IMPRIM,1011)
            ELSE IF ( I .EQ. 2 ) THEN
               WRITE (IMPRIM,1012)
            ELSE IF ( I .EQ. 3 ) THEN
               WRITE (IMPRIM,1013)
            ELSE IF ( I .EQ. 4 ) THEN
               WRITE (IMPRIM,1014)
            ELSE IF ( I .EQ. 5 ) THEN
               WRITE (IMPRIM,1015)
            ELSE IF ( I .EQ. 6 ) THEN
               WRITE (IMPRIM,1016)
            ELSE IF ( I .EQ. 7 ) THEN
               WRITE (IMPRIM,1017)
            ELSE IF ( I .EQ. 8 ) THEN
               WRITE (IMPRIM,1018)
            END IF
         J1 = M(IAMIL2+I-1)
         IA = K(3*I-1)
         KK = I/5+1
         GO TO(1021,1022),KK
C
 1021    CONTINUE
         DO 4 J=1,J1
            IF ( ILANG.EQ.1 ) THEN
               WRITE (IMPRIM,103) M(IA),M(IA+3),NOM(M(IA+4)+3)
            ELSE
               WRITE (IMPRIM,103) M(IA),M(IA+3),NOM(M(IA+4))
            END IF
            MM = M(IA+4)
            IF ( MM .EQ. 1 ) THEN
               WRITE (IMPRIM,104) M(IA+5),M(IA+6)
            ELSE IF ( MM .EQ. 2 ) THEN
               WRITE (IMPRIM,105) M(IA+5),M(IA+6)
            END IF
            IA = IA+7
    4    CONTINUE
         GO TO 1
 1022    CONTINUE
         DO 7 J=1,J1
            IF ( ILANG.EQ.1 ) THEN
               WRITE (IMPRIM,106) (M(IA+JJ-1),JJ=1,4),NOM(M(IA+4)+3)
            ELSE
               WRITE (IMPRIM,106) (M(IA+JJ-1),JJ=1,4),NOM(M(IA+4))
            END IF
            MM = M(IA+4)
            IF ( MM .EQ. 1 ) THEN
               WRITE (IMPRIM,104) M(IA+5),M(IA+6)
            ELSE IF ( MM .EQ. 2 ) THEN
               WRITE (IMPRIM,105) M(IA+5),M(IA+6)
            END IF
            IA = IA+7
    7    CONTINUE
C
    1 CONTINUE
C
C 102 FORMAT(/' TABLE  M I L 2'/1X,14('-')/2X,                          #GB
C    +       'INFORMATION ( NUMBER OF SETS ) OR NOT ( 0 )'//            #GB
C    +       15X,50('-')/15X,'|',12X,'|',2(17X,'|')/                    #GB
C    +       15X,'|',12X,'|',2X,' SUB-DOMAINS ',2X,'|',5X,              #GB
C    +       'ELEMENTS',4X,'|'/15X,'|',12X,'|',2(17X,'|')/15X,50('-')/  #GB
C    +       15X,'|',2X,'VOLUMES',3X,'|',2(6X,I5,6X,'|')/15X,'|',       #GB
C    +       2X,'SURFACES',2X,'|',2(6X,I5,6X,'|')/15X,'|',2X,           #GB
C    +       'LINES ',4X,'|',2(6X,I5,6X,'|')/15X,'|',2X,'POINTS',       #GB
C    +       4X,'|',2(6X,I5,6X,'|')/15X,50('-')/)                       #GB
C1011 FORMAT(/' TABLE  M I L 3'/1X,14('-')/2X,                          #GB
C    +          'DESCRIPTION OF VOLUMETRIC SUB-DOMAINS'//)              #GB
C1012 FORMAT(/' TABLE  M I L 4'/1X,14('-')/2X,                          #GB
C    +         'DESCRIPTION OF REFERENCES FOR SURFACES'//)              #GB
C1013 FORMAT(/' TABLE  M I L 5'/1X,14('-')/2X,                          #GB
C    +          'DESCRIPTION OF REFERENCES FOR LINES'//)                #GB
C1014 FORMAT(/' TABLE  M I L 6'/1X,14('-')/2X,                          #GB
C    +          'DESCRIPTION OF REFERENCES FOR POINTS'//)               #GB
C1015 FORMAT(/' TABLE  M I L 7'/1X,14('-')/2X,                          #GB
C    +          'DESCRIPTION OF VOLUMES BY ELEMENT'//)                  #GB
C1016 FORMAT(/' TABLE  M I L 8'/1X,14('-')/2X,                          #GB
C    +         'DESCRIPTION OF SURFACES BY ELEMENT'//)                  #GB
C1017 FORMAT(/' TABLE  M I L 9'/1X,14('-')/2X,                          #GB
C    +         'DESCRIPTION OF LINES BY ELEMENT'//)                     #GB
C1018 FORMAT(/' TABLE  M I L A'/1X,14('-')/2X,                          #GB
C    +          'DESCRIPTION OF POINTS BY ELEMENT'//)                   #GB
C 103 FORMAT(' REFERENCE  ( OR SUB-DOMAIN ) NUMBER : ',I6/              #GB
C    +    ' TYPE OF THE ELEMENT ( > 0 : ISOTROPIC,',                    #GB
C    +    ' < 0 : ANISOTROPIC ) : ',I6/                                 #GB
C    +    ' USE OF A ',A)                                               #GB
C 104 FORMAT(' NAME OF THE TABLE : ',A4,/,' ADRESS IN IT : ',I6/)       #GB
C 105 FORMAT(' OPTION OF THE SUBROUTINE : ',I6,/,' ADRESS IN ',         #GB
C    +              'THE OUTPUT TABLE OF THE SUB. : ',I6/)              #GB
C 106 FORMAT(' ELEMENT NUMBER : ',I6/' ADRESS IN MAIL (',               #GB
C    +       ' TO BE COMPUTED LATER ) : ',I6/                           #GB
C    +       ' FACE NUMBER ( RESP. EDGE NODE )  : ',I6/' ELEM',         #GB
C    +       ' ENT TYPE ( > 0 ISOTROPIC , < 0 : ANISOT'                 #GB
C    +       ,'ROPIC ) : ',I6/' USE OF A ',A)                           #GB
C
  102 FORMAT(/' TABLEAU  M I L 2'/1X,16('-')/2X,                        #F
     +       ' PRESENCE ( NOMBRE DE GROUPES ) OU ABSENCE ( 0 ) DE RENSE'#F
     +,'IGNEMENT'//15X,50('-')/15X,'|',12X,'|',2(17X,'|')/              #F
     +       15X,'|',12X,'|',2X,'SOUS-DOMAINES',2X,'|',5X,              #F
     +       'ELEMENTS',4X,'|'/15X,'|',12X,'|',2(17X,'|')/15X,50('-')/  #F
     +       15X,'|',2X,'VOLUMES',3X,'|',2(6X,I5,6X,'|')/15X,'|',       #F
     +       2X,'SURFACES',2X,'|',2(6X,I5,6X,'|')/15X,'|',2X,           #F
     +       'LIGNES',4X,'|',2(6X,I5,6X,'|')/15X,'|',2X,'POINTS',       #F
     +       4X,'|',2(6X,I5,6X,'|')/15X,50('-')/)                       #F
 1011 FORMAT(/' TABLEAU  M I L 3'/1X,16('-')/2X,                        #F
     +          'DESCRIPTION DES SOUS DOMAINES VOLUMIQUES'//)           #F
 1012 FORMAT(/' TABLEAU  M I L 4'/1X,16('-')/2X,                        #F
     +         'DESCRIPTION DES NUMEROS DE REFERENCE DES SURFACES'//)   #F
 1013 FORMAT(/' TABLEAU  M I L 5'/1X,16('-')/2X,                        #F
     +          'DESCRIPTION DES NUMEROS DE REFERENCE DES LIGNES'//)    #F
 1014 FORMAT(/' TABLEAU  M I L 6'/1X,16('-')/2X,                        #F
     +          'DESCRIPTION DES NUMEROS DE REFERENCE DES POINTS'//)    #F
 1015 FORMAT(/' TABLEAU  M I L 7'/1X,16('-')/2X,                        #F
     +          'DESCRIPTION DES VOLUMES PAR ELEMENT'//)                #F
 1016 FORMAT(/' TABLEAU  M I L 8'/1X,16('-')/2X,                        #F
     +         'DESCRIPTION DES SURFACES PAR ELEMENT'//)                #F
 1017 FORMAT(/' TABLEAU  M I L 9'/1X,16('-')/2X,                        #F
     +         'DESCRIPTION DES LIGNES PAR ELEMENT'//)                  #F
 1018 FORMAT(/' TABLEAU  M I L A'/1X,16('-')/2X,                        #F
     +          'DESCRIPTION DES POINTS PAR ELEMENT'//)                 #F
  103 FORMAT(' NUMERO DE REFERENCE ( OU DE SOUS-DOMAINE ) : ',I6/       #F
     + ' TYPE DE L''ELEMENT ( > 0 : ISOTROPE, < 0 : ANISOTROPE ) : ',I6/#F
     +    ' TRAITEMENT PAR ',A)                                         #F
  104 FORMAT(' NOM DU TABLEAU : ',A4,/,' ADRESSE DANS CELUI-CI : ',I6/) #F
  105 FORMAT(' OPTION DU SOUS-PROGRAMME : ',I6,/,' ADRESSE DANS ',      #F
     +              'LE TABLEAU DE RETOUR DU SP : ',I6/)                #F
  106 FORMAT(' NUMERO DE L''ELEMENT : ',I6/' ADRESSE DANS MAIL (',      #F
     +       ' NON INITIALISEE A LA CREATION DE LA S.D ) : ',I6/        #F
     +       ' NUMERO DE LA FACE ( RESP. ARETE NOEUD ) : ',I6/' TYPE',  #F
     +       ' DE L''ELEMENT ( > 0 ISOTROPE , < 0 : ANISOT'             #F
     +       ,'ROPE ) : ',I6/' TRAITEMENT PAR ',A)                      #F
C
       END
