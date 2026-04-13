      SUBROUTINE LITAB(NT,NFIC,NOMSD,JBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LECTURE DES TABLEAUX ASSOCIES A UNE SD ET ECRITURE SUR FICHIER
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ARGUMENTS :
C  ---------
C  NT     : NOMBRE DE TABLEAUX A LIRE
C  NFIC   : NUMERO LOGIQUE DU FICHIER
C  NOMSD  : NOM DE LA S.D.
C  JBACK  : NOMBRE D'ENREGISTREMENTS QUE LE PROGRAMME APPELANT
C           DEVRA EFFACER EN CAS D'ERREUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MICHEL POSS ; JEAN-MARC FOUET ; PL GEORGE
C  ...................................................................
      DOUBLE PRECISION DIBUF
      LOGICAL ITEST,ISORT  
      CHARACTER*4 JTEST,NOMSD
      DIMENSION IBUF(3),ITEXT(17),IA(72),XBUF(2)
      EQUIVALENCE (DIBUF,IBUF(1)),(XBUF(1),IBUF(1))
C
      IMPRIM = IINFO('IMPRIMANTE')
      MOINS  = ICHAR4('-   ')
      JCAR   = ICHAR4('''   ')
      IBACK = 0
      WRITE (IMPRIM,1000) NOMSD,NT
      IF ( NT .EQ. 0 ) GO TO 18
      WRITE (IMPRIM,1005)
      DO 17 J1=1,NT
         WRITE (IMPRIM,1010) J1,NOMSD
    1    WRITE (IMPRIM,1015)
         JBACK = JBACK + IBACK
         IBACK = 0
         CALL LECTU1(4,IBUF(1))
         CALL LECTUT(1,IBUF(2),2)
         N2 = IBUF(2)
         N3 = IBUF(3)
         IF ( N2.EQ.5  .OR.  N2.EQ.6) IBUF(3) = IBUF(3)*2
         IF ( N2 .EQ. 4 ) IBUF(3) = (IBUF(3)+3)/4
         IBACK = IBACK + 1
         WRITE(NFIC,2035) (IBUF(J2),J2=1,3)
         N4 = IBUF(1)
         WRITE (IMPRIM,1040) N4
         IF ( N2 .EQ. 4 ) GO TO 11
         DO 10 J2=1,N3
            WRITE (IMPRIM,1045) N4,J2
            IF (N2.EQ.5) THEN
               CALL LIBRDP(DIBUF)
            ELSE
               CALL LECTU1(N2,IBUF(1))
            END IF
            GO TO (5,6,7,10,8,9,10),N2
    5       WRITE(NFIC,2050) IBUF(1),N4,J2
            IBACK = IBACK + 1
            GO TO 10
    6       WRITE(NFIC,2055) XBUF(1),N4,J2
            IBACK = IBACK + 1
            GO TO 10
    7       WRITE(NFIC,2060) IBUF(1),N4,J2
            IBACK = IBACK + 1
            GO TO 10
    8       WRITE(NFIC,2065) DIBUF,N4,J2
            IBACK = IBACK + 1
            GO TO 10
    9       WRITE(NFIC,2070) XBUF(1),XBUF(2),N4,J2
            IBACK = IBACK + 1
   10 CONTINUE
      GO TO 13
C
   11 DO 12 J2=1,N3
   12    IA(J2) = MOINS
C
      WRITE (IMPRIM,1075) N3
      WRITE (IMPRIM,1080) (IA(M),M=1,N3),JCAR
      N5 = IBUF(3)
      CALL LECTUT(4,IA,N5)
      WRITE(NFIC,2085) (IA(J2),J2=1,N5),JCAR
      IBACK = IBACK + 1
C
   13 WRITE (IMPRIM,1090) N4
      CALL LECTUT(4,ITEXT,15)
      WRITE(NFIC,2095) (ITEXT(J2),J2=1,15)
      IBACK = IBACK + 1
   14 WRITE (IMPRIM,1100) N4
      CALL LIBMAJ(JTEST)
      CALL REPONS(JTEST,ITEST,ISORT)
      IF ( ISORT ) GO TO 14
      IF ( ITEST ) GO TO 15
      GO TO 17
   15 DO 16 J2=1,IBACK
   16    BACKSPACE NFIC
      IBACK = 0
      GO TO 1
   17 CONTINUE
   18 JBACK = JBACK + IBACK
C
C1000 FORMAT(' NUMBER OF ASSOCIATED TABLES FOR THE D.S. ',A4,' : ',I6)  #GB
C1005 FORMAT(' FOR EACH GIVEN TABLE ENTER:',/,                          #GB
C    +       '   ITS NAME                 (A)  NOMTAB '/                #GB
C    +       '   ITS TYPE ( 1 TO 6 )      (I)  NTYTAB '/                #GB
C    + '   **  INTEGER 1 , SP  2 , DP  5 , LOGICAL  3 , CHARACTER 4...'/#GB
C    +       '   **  HEAT PROBLEM       : SINGLE PRECISION => TYPE 2'/  #GB
C    +       '   **  ELASTICITY PROBLEM : DOUBLE PRECISION => TYPE 5'/  #GB
C    +       '   ITS NUMBER OF VARIABLES  (I)  NBVAR ')                 #GB
C1015 FORMAT(' --  NOMTAB  NTYTAB   NBVAR  ? ')                         #GB
C1040 FORMAT(' **  THE VARIABLES OF THE TABLE   ',A4)                   #GB
C1045 FORMAT(1X,' --  ',A4,'(',I6,') = ? ')                             #GB
C1090 FORMAT(' **  COMMENTS ABOUT THE TABLE ',A4,/,                     #GB
C    +'        (60 CHARACTERS MAXI BETWEEN '')')                        #GB
C1100 FORMAT(' -- RE-ENTER THE CHARACTERISTICS OF THE TABLE :',         #GB
C    +       A4,' (YES-NO) ?')                                          #GB
C1010 FORMAT(' **  TABLE   ',I6,'  ASSOCIATED WITH THE D.S. ',A4)       #GB
C1080 FORMAT(2X,''' ',60A1,' ''')                                       #GB
C1075 FORMAT(' --  ENTER THE ',I6,' CHARACTERS OF THE TABLE ?')         #GB
C2035 FORMAT(2X,A4,2X,I6,2X,I6,T41,'$ NAME TYPE NBREMOT')               #GB
C2095 FORMAT(2X,''' ',15A4,'  ''',T70,'$ CONTENU')                      #GB
C2085 FORMAT(2X,''' ',18A4,' ''')                                       #GB
C2050 FORMAT(2X,I6,T41,'$ ',A4,'(',I3,')')                              #GB
C2055 FORMAT(2X,E12.6E2,T41,'$ ',A4,'(',I3,')')                         #GB
C2060 FORMAT(2X,L1,T41,'$ ',A4,'(',I3,')')                              #GB
C2065 FORMAT(2X,D20.9,T41,'$ ',A4,'(',I3,')')                           #GB
C2070 FORMAT(2X,2E18.9E2,T41,'$ ',A4,'(',I3,')')                        #GB
C
 1000 FORMAT(' NOMBRE DE TABLEAUX ASSOCIES A LA S.D. ',A4,' : ',I6)     #F
 1005 FORMAT(' POUR CHAQUE TABLEAU DECRIT :',/,                         #F
     +       '   SON NOM                  (A)  NOMTAB '/                #F
     +       '   SON TYPE ( 1 A 6 )       (I)  NTYTAB '/                #F
     + '   **  ENTIER 1 , SP  2 , DP  5 , LOGIQUE  3 , CHARACTER 4...'/ #F
     +       '   **  EN THERMIQUE  : SIMPLE PRECISION => TYPE 2'/       #F
     +       '   **  EN ELASTICITE : DOUBLE PRECISION => TYPE 5'/       #F
     +       '   SON NOMBRE DE VARIABLES  (I)  NBVAR ')                 #F
 1015 FORMAT(' --  NOMTAB  NTYTAB   NBVAR  ? ')                         #F
 1040 FORMAT(' **  LES VARIABLES DU TABLEAU ',A4)                       #F
 1045 FORMAT(1X,' --  ',A4,'(',I6,') = ? ')                             #F
 1090 FORMAT(' **  COMMENTAIRES SUR LE TABLEAU ',A4,/,                  #F
     +'        (60 CARACTERES MAXI ENTRE '')')                          #F
 1100 FORMAT(' --  REDONNER LES CARACTERISTIQUES DE CE TABLEAU :',      #F
     +       A4,' (OUI-NON) ?')                                         #F
 1010 FORMAT(' **  TABLEAU ',I6,'  ASSOCIE A LA S.D. ',A4)              #F
 1080 FORMAT(2X,''' ',60A1,' ''')                                       #F
 1075 FORMAT(' --  DONNER LES ',I6,' CARACTERES DU TABLEAU ?')          #F
 2035 FORMAT(2X,A4,2X,I6,2X,I6,T41,'$ NOM TYPE NBREMOT')                #F
 2095 FORMAT(2X,''' ',15A4,'  ''',T70,'$ CONTENU')                      #F
 2085 FORMAT(2X,''' ',18A4,' ''')                                       #F
 2050 FORMAT(2X,I6,T41,'$ ',A4,'(',I3,')')                              #F
 2055 FORMAT(2X,E12.6E2,T41,'$ ',A4,'(',I3,')')                         #F
 2060 FORMAT(2X,L1,T41,'$ ',A4,'(',I3,')')                              #F
 2065 FORMAT(2X,D20.9,T41,'$ ',A4,'(',I3,')')                           #F
 2070 FORMAT(2X,2E18.9E2,T41,'$ ',A4,'(',I3,')')                        #F
C
      END
