      SUBROUTINE CNVAPH(M,XM,NFDATA,DETAIL,NPOINT,NBRELI,NUMLI,NS1L,
     +                  ICONT,IBACK,CTYPE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOPO
C  ---    MOT CLE 'TRIH'  ET 'TRIA'
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  P-L GEORGE     INRIA 85
C  ....................................................................
      CHARACTER*4 OUINON,CTYPE*1,NOMFIC*72
      LOGICAL ITEST,ISORT,DETAIL,ICONT
      DIMENSION M(*),XM(*),NUMLI(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
      IF ( DETAIL ) THEN
         IF (CTYPE .EQ. 'H') THEN
              WRITE (IMPRIM,1000)
         ELSE
              WRITE (IMPRIM,1001)
         ENDIF
      ENDIF
    1 CONTINUE
      IF (CTYPE .EQ. 'H') THEN
          WRITE (IMPRIM,1004)
      ELSE
          WRITE (IMPRIM,1005)
      ENDIF
      CALL LIBENT(NCOMP)
      NCOMP = NCOMP + 1
      WRITE (IMPRIM,2005) NCOMP
      NBRINT = 0
C
    2 WRITE (IMPRIM,1010)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 2
      IF ( ITEST ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1011)
         WRITE (IMPRIM,1015)
         CALL LIBENT(NBRINT)
         IF ( ICONT ) THEN
            IF ( NBRINT .GT. NPOINT ) THEN
               WRITE (IMPRIM,1006)
               CALL LIBENT(NBRINT)
            END IF
         END IF
         WRITE (IMPRIM,1060)
      END IF
C
    3 CONTINUE 
      IF ( CTYPE .EQ. 'H' ) THEN
         IF ( NBRINT .NE. 0 ) THEN
            WRITE (IMPRIM,1020)
         ELSE
            WRITE (IMPRIM,1021)
         END IF
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 3
         IOPT = 0
         IF ( NBRINT .EQ. 0 ) THEN
            IF ( ITEST ) IOPT = 1
         ELSE
            IF ( ITEST ) IOPT = -1
         END IF 
      ELSE IF ( CTYPE .EQ. 'A' ) THEN
         WRITE (IMPRIM,1022)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 3
         IOPT = 0
         IF ( ITEST ) IOPT = 1
      END IF
C
C     TRAITEMENT PARTICULIER (CONTROLE OU QUADRANGLE)
 4    IF ( CTYPE .EQ. 'A' ) THEN
C        GENERATION DE QUADRANGLE
         WRITE (IMPRIM,1071)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 4
         IF ( ITEST ) IOPT = IOPT + 20
      END IF

 14    CONTINUE
C     METHODE AVEC CONTROLE
      WRITE (IMPRIM,1072)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 14
      IF ( ITEST ) THEN
          IOPT = IOPT + 10
      END IF

    
      IBACK = IBACK + 1
      WRITE(NFDATA,2000) NCOMP,NBRINT,IOPT
C
C     DONNEES SPECIFIQUES POUR UN MAILLAGE CONTROLE
      IF ( (IOPT .EQ. 10) .OR. (IOPT .EQ. 11) 
     +      .OR. (IOPT .EQ. 30) .OR. (IOPT .EQ. 31)  ) THEN
C        NOPO D'ENTREE
         WRITE(IMPRIM,1073)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIV)
         WRITE(NFDATA,2001) NOMFIC
         WRITE(NFDATA,2002) NIV
C        B DE CONTROLE
         WRITE(IMPRIM,1074)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIV)
         WRITE(NFDATA,2001) NOMFIC
         WRITE(NFDATA,2003) NIV
         WRITE(IMPRIM,1075) 
      ENDIF


      IF ( NCOMP .NE. 1 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1030) NCOMP
      END IF
      ILIG = 1
      NBRTOT = 0
      DO 5 K=1,NCOMP
         IF ( NCOMP .EQ. 1 ) THEN
            NSIGN = NS1L
            NBRE = NBRELI
            LONG = NBRE
            GO TO 51
         END IF
         IF ( K .NE. 1 ) THEN
            WRITE (IMPRIM,1035) K
         ELSE
            WRITE (IMPRIM,1036) K
         END IF
         CALL LIBENT(NBRE)
         LONG = NBRE
         NBRTOT = NBRTOT + NBRE
         IF ( ICONT )  THEN
   52       CONTINUE
            IF ( NBRTOT .GT. NBRELI ) THEN
               WRITE (IMPRIM,1042) NBRELI
               NBRTOT = NBRTOT - NBRE
               CALL LIBENT(NBRE)
               NBRTOT = NBRTOT + NBRE
               GO TO 52
            END IF
         END IF
         IF ( K .NE. 1 ) THEN
            CALL LIBENT(NSIGN)
         ELSE
            NSIGN = NS1L
         END IF
   51    CONTINUE
         IF ( NSIGN .LE. 0 )  NBRE = - NBRE
         IBACK = IBACK + 1
         WRITE(NFDATA,2035) NBRE
         IF ( LONG .NE. 0 ) THEN
            WRITE (IMPRIM,1050)
            WRITE (IMPRIM,1051) (NUMLI(II),II=ILIG,ILIG+LONG-1)
            IF ( NSIGN .LE. 0 ) THEN
               WRITE (IMPRIM,1053) NUMLI(ILIG)
            ELSE
               WRITE (IMPRIM,1052) NUMLI(ILIG)
            END IF
         END IF
         ILIG = ILIG + LONG
    5 CONTINUE
C
      IF ( NBRINT .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1040) NBRINT
         DO 6 K=1,NBRINT
            WRITE (IMPRIM,1045) K
            CALL LIBENT(NOPOI)
            CALL LIBRSP(DIAM)
            IF ( ICONT ) THEN
               IF ( NOPOI .GT. NPOINT ) THEN
                  WRITE (IMPRIM,1041) NPOINT
                  CALL LIBENT(NOPOI)
               END IF
            END IF
            IBACK = IBACK + 1
            WRITE (NFDATA,2045) NOPOI,DIAM
    6    CONTINUE
      END IF
C
C1000 FORMAT(' NUMBER OF COMPONENTS ',/,                                #GB
C    +        '      (HOLES + INTERNAL EDGES)             (I) NCOMP')   #GB
C1001 FORMAT(' NUMBER OF COMPONENTS ',/,                                #GB
C    +        '      (HOLES)                              (I) NCOMP')   #GB
C1004 FORMAT(' --  NCOMP (HOLES + INTERNAL EDGES) ?')                   #GB
C1005 FORMAT(' --  NCOMP (HOLES) ?')                                    #GB
C2005 FORMAT(' ** THE BOUNDARY HAS ',I6,' CONNECTED COMPONENT(S)')      #GB
C1010 FORMAT(                                                           #GB
C    +  ' DO YOU WANT TO SPECIFY SOME INTERNAL MESH POINTS (YES-NO) ?') #GB
C1011 FORMAT(' NUMBER OF INTERNAL POINTS                  (I) NBRINT')  #GB
C1015 FORMAT(' -- NBRINT ?')                                            #GB
C1006 FORMAT(' %%  ERROR CNVAPH : NBRINT > NPOINT ',I6/                 #GB
C    +       '     RE-ENTER NBRINT ')                                   #GB
C1020 FORMAT(' SOME OTHER INTERNAL POINTS MUST BE CREATED (YES-NO) ?')  #GB
C1021 FORMAT(                                                           #GB
C    +  ' SHALL INTERNAL MESH POINTS BE AUTOMATICALLY GENERATED ',      #GB
C    +  ' (YES-NO) ?')                                                  #GB
C1022 FORMAT(' FAST SEARCH OPTION                           (YES-NO) ?')#GB
C2000 FORMAT(3I6,T41,'$ NCOMP NBRINT IOPT $')                           #GB
C1030 FORMAT(' FOR THE ',I6,' COMPONENT(S) OF THE CONTOUR '/            #GB
C    +       '      ITS LINE NUMBER                       (I) NBRLIG'/  #GB
C    +       '      THE DIRECTION OF ITS LINE 1           (I) NS1L'/    #GB
C    +       '      1: FROM NEXT1 TOWARDS NEXT2, -1: OTHERWISE '/       #GB
C    +       '      ( FOR THE COMPONENTS OTHER THAN FIRST ONE) ')       #GB
C1035 FORMAT(' --  COMPONENT NUMBER ',I6,' : NBRLIG NS1L ? ')           #GB
C1036 FORMAT(' --  COMPONENT NUMBER ',I6,' : NBRLIG ?')                 #GB
C2035 FORMAT(I6,T41,'$ COMPONENT $')                                    #GB
C1040 FORMAT(' NUMBER OF THE ',I6,' FIXED INTERNAL POINT  (I) NOPOINT'/ #GB
C    +       ' DIAMETER ( '' H '' ) AROUND THESE POINTS   (R) DIAMETRE')#GB
C1045 FORMAT(' -- NOPOINT AND DIAMETRE (',I6,' ) ?')                    #GB
C2045 FORMAT(I6,6X,E13.5E2,T41,'$ POINT INTERNE $')                     #GB
C1041 FORMAT(' %% ERROR CNVAPH : THIS INTERNAL POINT IS NOT A',         #GB
C    +       ' CHARACTERISTIC POINT'/'    RE-ENTER ITS NUMBER < ',I6)   #GB
C1042 FORMAT(' %% ERROR CNVAPH : THIS LINE NUMBER IS NOT ',             #GB
C    +       'COMPATIBLE WITH THE TOTAL OF LINE NUMBERS (',I6,')'/      #GB
C    +       '    RE-ENTER THIS NUMBER ')                               #GB
C1050 FORMAT(' ** THIS BOUNDARY IS FORMED BY THE FOLLOWING LINES :')    #GB
C1051 FORMAT(5I6)                                                       #GB
C1052 FORMAT(' ** LINE : ',I6,' RUNS IN THE POSITIVE DIRECTION')        #GB
C1053 FORMAT(' ** LINE : ',I6,' RUNS IN THE NEGATIVE DIRECTION')        #GB
C1060 FORMAT(' ** WARNING : IN ORDER TO REGULARISE THE MESH '/          #GB
C    +       '              USE KEYWORD ''REGU'' AFTER ''TRIH''')       #GB
C1071 FORMAT(' DO YOU WANT TO CREATE QUADRANGLES ?')                    #GB
C1072 FORMAT(' DO YOU WANT TO CREATE A CONTROLLED MESH ?',              #GB
C    +       ' YOU WILL HAVE TO GIVE AN INITIAL MESH AND ',/,           #GB
C    +      '                       A DATA STRUCTURE B FOR THE CONTROL')#GB
C1073 FORMAT(' NAME ET LEVEL OF THE INITIAL MESH ')                     #GB
C1074 FORMAT(' NAME ET LEVEL OF THE DATA STRUCTURE B ')                 #GB
C1075 FORMAT(' %% WARNING BEFORE EXECUTING THIS COMMAND FILE CHECK ',/  #GB
C    +       ' THAT THE REFERENCE OF THE CHARACTERISTIC IS NEGATIVE ')  #GB
C2001 FORMAT(A)                                                         #GB
C2002 FORMAT(I4,T41,'$ NAME AND LEVEL OF THE INITIAL MESH')             #GB
C2003 FORMAT(I4,T41,'$ NAME AND LEVEL OF THE DATA STRUCTURE B')         #GB
C
 1000 FORMAT(' NOMBRE DE COMPOSANTES INTERNES ',/,                      #F
     +       '         (TROUS + ARETES FORCEES)           (I) NCOMP')   #F
 1001 FORMAT(' NOMBRE DE COMPOSANTES INTERNES ',/,                      #F
     +       '         (TROUS)                            (I) NCOMP')   #F
 1004 FORMAT(' --  NCOMP (TROUS + ARETES FORCEES) ?')                   #F
 1005 FORMAT(' --  NCOMP (TROUS) ?')                                    #F
 2005 FORMAT(' ** LE CONTOUR A DONC ',I6,' COMPOSANTE(S) CONNEXE(S)')   #F
 1010 FORMAT(' FORCEZ-VOUS DES POINTS INTERNES (OUI-NON) ?')            #F
 1011 FORMAT(' NOMBRE DE POINTS INTERNES                  (I) NBRINT')  #F
 1015 FORMAT(' -- NBRINT ?')                                            #F
 1006 FORMAT(' %%  ERREUR CNVAPH : NBRINT > NPOINT ',I6/                #F
     +       '     REDONNER NBRINT ')                                   #F
 1020 FORMAT(' LE MAILLEUR CREERA D AUTRES POINTS INTERNES (OUI-NON) ?')#F
 1022 FORMAT(' OPTION DE RECHERCHE RAPIDE                  (OUI-NON) ?')#F
 1021 FORMAT(' LE MAILLEUR CREERA DES POINTS INTERNES      (OUI-NON) ?')#F
 2000 FORMAT(3I6,T41,'$ NCOMP NBRINT IOPT $')                           #F
 1030 FORMAT(' POUR LES ',I6,' COMPOSANTE(S) DU CONTOUR '/              #F
     +       '      SON NOMBRE DE LIGNE                   (I) NBRLIG'/  #F
     +       '      LE SENS DE PARCOURS DE SA LIGNE 1     (I) NS1L'/    #F
     +       '      ( POUR LES COMPOSANTES AUTRES QUE LA PREMIERE) ')   #F
 1035 FORMAT(' --  COMPOSANTE NUMERO ',I6,' : NBRLIG NS1L ? ')          #F
 1036 FORMAT(' --  COMPOSANTE NUMERO ',I6,' : NBRLIG ?')                #F
 2035 FORMAT(I6,T41,'$ COMPOSANTE $')                                   #F
 1040 FORMAT(' NUMERO  DES ',I6,' POINTS INTERNES FORCES (I) NOPOINT'/  #F
     +       ' DIAMETRE ( '' H '' ) AUTOUR DE CES POINTS (R) DIAMETRE') #F
 1045 FORMAT(' -- NOPOINT ET DIAMETRE (',I6,' ) ?')                     #F
 2045 FORMAT(I6,6X,E13.5E2,T41,'$ POINT INTERNE $')                     #F
 1041 FORMAT(' %% ERREUR CNVAPH : CE POINT INTERNE N''EST PAS UN POINT',#F
     +       ' GROSSIER'/'    REDONNER SON NUMERO < ',I6)               #F
 1042 FORMAT(' %% ERREUR CNVAPH : CE NOMBRE DE LIGNES N''EST PAS ',     #F
     +       'COMPATIBLE AVEC LE NOMBRE TOTAL DE LIGNES (',I6,')'/      #F
     +       '    REDONNER CE NOMBRE ')                                 #F
 1050 FORMAT(' ** CE CONTOUR EST DEFINI PAR LES LIGNES SUIVANTES :')    #F
 1051 FORMAT(5I6)                                                       #F
 1052 FORMAT(' ** PARCOURS DE LA LIGNE : ',I6,' DANS LE SENS DIRECT')   #F
 1053 FORMAT(' ** PARCOURS DE LA LIGNE : ',I6,' DANS LE SENS INDIRECT') #F
 1060 FORMAT(' ** WARNING : POUR REGULARISER LE MAILLAGE '/             #F
     +       '              PRENDRE LE MOT-CLE ''REGU'' APRES ''TRIH''')#F
 1071 FORMAT(' VOULEZ-VOUS CREER DES QUADRANGLES ?')                    #F
 1072 FORMAT(' VOULEZ-VOUS CREER UN MAILLAGE CONTROLE ?',/,             #F
     +       ' VOUS DEVREZ DONNER UN MALLAGE INITIAL ET ',/,            #F
     +       '                    UNE STRUCTURE B DE CONTROLE')         #F
 1073 FORMAT(' NOM ET NIVEAU DU MAILLAGE INITIAL ')                     #F
 1074 FORMAT(' NOM ET NIVEAU DE LA STRUCTURE B DE CONTROLE')            #F
 1075 FORMAT(' %% ATTENTION AVANT D''EXECUTER CE FICHIER DE COMMANDES',/#F
     +       ' ASSUREZ-VOUS QUE LA REFERENCE DES POINTS',               #F
     +       ' CARACTERISTIQUES EST NEGATIVE ')                         #F
 2001 FORMAT(A)                                                         #F
 2002 FORMAT(I4,T41,'$ NOM ET NIVEAU DU MAILLAGE INITIAL')              #F
 2003 FORMAT(I4,T41,'$ NOM ET NIVEAU DE LA B DE CONTROLE')              #F
C
      END
