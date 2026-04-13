      SUBROUTINE CNVA3C(M,XM,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOP3
C  ---    MOT CLE 'MANU'
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE  INRIA 1985
C  ...................................................................
      CHARACTER*68 TEXTE,OUINON*4
      LOGICAL ITEST,ISORT,ICONT,DETAIL
      DIMENSION M(*),XM(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
C   MOT CLE 'MANU'
C   -------------
    1 IF ( DETAIL ) WRITE (IMPRIM,1000)
      WRITE (IMPRIM,1005)
      CALL LIBENT(IMPRE)
      CALL LIBENT(NIVEAU)
      CALL LIBENT(NE)
C
      IF ( NE .EQ. 0 ) THEN
    2    WRITE (IMPRIM,1006)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 2
         IF ( ITEST ) RETURN
         GO TO 1
      END IF
C     --- ADRESSER UN TABLEAU  ---
      LONG = 31 * NE
      IATAB = 0
      CALL READRE(1,'AUX1',IATAB,LONG,M,IRET)
C
      IBACK = IBACK + 1
      WRITE(NFDATA, 2000) IMPRE,NIVEAU,NE
      IF ( DETAIL ) WRITE (IMPRIM,1010)
      DO 10 J1 = 1,NE
         IA = IATAB + 31 * ( J1 - 1 )
         WRITE (IMPRIM,1040) J1
         WRITE (IMPRIM,1015)
         CALL LIBENT(NTYP)
         CALL LIBENT(NUDSD)
         M(IA  ) = NTYP
         M(IA+1) = NUDSD
         LONGS =  NBSOME(NTYP)
         LONGA =  NBARET(NTYP)
         LONGF =  NBFACE(NTYP)
         M(IA+2) = LONGS
         M(IA+3) = LONGA
         M(IA+4) = LONGF
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,1020) LONGS
            IF ( NTYP.GE.3 .AND. NTYP.NE.9 ) WRITE (IMPRIM,1030) LONGA
     +         ,LONGF
         END IF
         IDEA = 4 + LONGS
         IDEF = IDEA + LONGA
         WRITE (IMPRIM,1025) LONGS,' NS ',LONGA,' NAR ',LONGF,' NFA ?'
         DO 3 K=1,LONGS
            CALL LIBENT(M(IA+4+K))
    3    CONTINUE
         DO 4 K=1,LONGA
            CALL LIBENT(M(IA+IDEA+K))
    4    CONTINUE
         DO 5 K=1,LONGF
            CALL LIBENT(M(IA+IDEF+K))
    5    CONTINUE
   10 CONTINUE
C     --- CONTROLE  ---
   11 WRITE (IMPRIM,3000)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 11
      IF ( .NOT. ITEST ) GO TO 20
      WRITE (IMPRIM,3010)
      CALL LIBMAJ(TEXTE)
      IF ( TEXTE(1:1) .EQ. 'A' ) THEN
C       ---  ANNULER  ---
        CALL TUER('AUX1',M)
        RETURN
      ELSE IF ( TEXTE(1:1) .EQ. 'M' ) THEN
C       ---  MODIFIER  ---
        WRITE (IMPRIM,3020)
        CALL LIBENT(NUM)
        IA = IATAB + 31 * ( NUM - 1 )
        WRITE (IMPRIM,1010)
        CALL LIBENT(M(IA))
        CALL LIBENT(M(IA+1))
        LONGS = NBSOME(M(IA))
        LONGA = NBARET(M(IA))
        LONGF = NBFACE(M(IA))
        M(IA+2) = LONGS
        M(IA+3) = LONGA
        M(IA+4) = LONGF
        WRITE (IMPRIM,1020) LONGS
        DO 12 K=1,LONGS
           CALL LIBENT(M(IA+4+K))
   12   CONTINUE
        IF ( LONGA .NE. 0 ) THEN
           WRITE (IMPRIM,1030) LONGA,LONGF
           DO 13 K=1,LONGA
              CALL LIBENT(M(IA+4+LONGS+K))
   13      CONTINUE
        END IF
        IF ( LONGF .NE. 0 ) THEN
           DO 14 K=1,LONGF
              CALL LIBENT(M(IA+4+LONGS+LONGA+K))
   14      CONTINUE
        END IF
        GO TO 11
      ELSE IF ( TEXTE(1:1) .EQ. 'I' ) THEN
C       ---  IMPRIMER  ---
      DO 15 J=1,NE
         IA = IATAB + 31 * ( J - 1 )
         LONG = M(IA+2)
         LONG1 = M(IA+3)
         LONG2 = M(IA+4)
         IF ( M(IA) .EQ. 2 ) THEN
         WRITE (IMPRIM,2002) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         ELSE IF ( M(IA) .EQ. 3 ) THEN
         WRITE (IMPRIM,2003) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (IMPRIM,2013) (M(IA+4+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 4 ) THEN
         WRITE (IMPRIM,2004) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (IMPRIM,2014) (M(IA+4+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 5 ) THEN
         WRITE (IMPRIM,2004) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (IMPRIM,2015) (M(IA+4+LONG+K),K=1,LONG1)
         WRITE (IMPRIM,2025) (M(IA+4+LONG+LONG1+K),K=1,LONG2)
         ELSE IF ( M(IA) .EQ. 6 ) THEN
         WRITE (IMPRIM,2006) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (IMPRIM,2016) (M(IA+4+LONG+K),K=1,LONG1)
         WRITE (IMPRIM,2026) (M(IA+4+LONG+LONG1+K),K=1,LONG2)
         ELSE IF ( M(IA) .EQ. 7 ) THEN
         WRITE (IMPRIM,2007) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (IMPRIM,2017) (M(IA+4+LONG+K),K=1,LONG1)
         WRITE (IMPRIM,2027) (M(IA+4+LONG+LONG1+K),K=1,LONG2)
         END IF
   15 CONTINUE
        GO TO 11
      ELSE
C       ---  ERREUR  ---
        GO TO 11
      END IF
C     ---  REPORT  ---
   20 CONTINUE
      DO 21 J=1,NE
         IA = IATAB + 31 * ( J - 1 )
         LONG = M(IA+2)
         LONG1 = M(IA+3)
         LONG2 = M(IA+4)
         IF ( M(IA) .EQ. 2 ) THEN
         WRITE (NFDATA,2002) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         ELSE IF ( M(IA) .EQ. 3 ) THEN
         WRITE (NFDATA,2003) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (NFDATA,2013) (M(IA+4+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 4 ) THEN
         WRITE (NFDATA,2004) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (NFDATA,2014) (M(IA+4+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 5 ) THEN
         WRITE (NFDATA,2004) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (NFDATA,2015) (M(IA+4+LONG+K),K=1,LONG1)
         WRITE (NFDATA,2025) (M(IA+4+LONG+LONG1+K),K=1,LONG2)
         ELSE IF ( M(IA) .EQ. 6 ) THEN
         WRITE (NFDATA,2006) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (NFDATA,2016) (M(IA+4+LONG+K),K=1,LONG1)
         WRITE (NFDATA,2026) (M(IA+4+LONG+LONG1+K),K=1,LONG2)
         ELSE IF ( M(IA) .EQ. 7 ) THEN
         WRITE (NFDATA,2007) M(IA),M(IA+1),(M(IA+4+K),K=1,LONG)
         WRITE (NFDATA,2017) (M(IA+4+LONG+K),K=1,LONG1)
         WRITE (NFDATA,2027) (M(IA+4+LONG+LONG1+K),K=1,LONG2)
         END IF
         IBACK = 0
   21 CONTINUE
C
      CALL TUER('AUX1',M)
C
C1000 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL NUMBER OF THE RESULTING MESH          (I)  NIVEAU'/#GB
C    +       ' NUMBER OF ELEMENTS OF THE DOMAIN TO MESH    (I)  NE')    #GB
C1005 FORMAT(' --  IMPRE NIVEAU NE ?')                                  #GB
C1006 FORMAT(' %% ERROR CNVA3C :  NE = 0 (YES-NO) ?')                   #GB
C2000 FORMAT(3I6,T41,'$ IMPRE NIVEAU NE')                               #GB
C1010 FORMAT(' PER ELEMENT : ITS TYPE                      (I)  NTYP'/  #GB
C    +       '  ( 2 BEAM ,    3 TRIANGLE ,  4 QUADRANGLE '/             #GB
C    +       '    5 TETRAHEDRON , 6 PENTAHEDRON , 7 HEXAHEDRON ) '/     #GB
C    +       '               THE SUB-DOMAIN NUMBER         (I)  NUDSD ')#GB
C1020 FORMAT(' NUMBER OF THE ',I6,' VERTICES               (I)  NSI ')  #GB
C1030 FORMAT(' REFERENCE OF THE ',I6,' EDGES               (I)  NARI '/ #GB
C    +       ' REFERENCE OF THE ',I6,' FACES               (I)  NFAI ') #GB
C1040 FORMAT(' ** ELEMENT NUMBER : ',I6)                                #GB
C1015 FORMAT(' --  NTYP NUDSD ? ')                                      #GB
C1025 FORMAT(' --  ',I6,A,I6,A,I6,A)                                    #GB
C2002 FORMAT(4I6,T41,'$ TYPE NUDSD NS1 NS2 ')                           #GB
C2003 FORMAT(5I6,T41,'$ TYPE NUDSD NS1 NS2 NS3')                        #GB
C2004 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 NS2 NS3 NS4')                    #GB
C2006 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 ... NS6 '/2I6)                   #GB
C2007 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 ... NS8'/4I6)                    #GB
C2013 FORMAT(3I6,T41,'$ NAR1 NAR2 NAR3 ')                               #GB
C2014 FORMAT(4I6,T41,'$ NAR1 NAR2 NAR3 NAR4 ')                          #GB
C2015 FORMAT(6I6,T41,'$ NAR1 .... NAR6 ')                               #GB
C2016 FORMAT(6I6,T41,'$ NAR1 .... NAR9 '/3I6)                           #GB
C2017 FORMAT(6I6,T41,'$ NAR1 .... NAR12 '/6I6)                          #GB
C2025 FORMAT(4I6,T41,'$ NFA1 .... NFA4 ')                               #GB
C2026 FORMAT(5I6,T41,'$ NFA1 .... NFA5 ')                               #GB
C2027 FORMAT(6I6,T41,'$ NFA1 .... NFA6 ')                               #GB
C3000 FORMAT(' --  REMAIN IN DATA ''MANU'' (YES-NO) ?'/                 #GB
C    +       '     ( TO LIST MODIFY OR DELETE ) ')                      #GB
C3010 FORMAT(' --  DELETE - MODIFY - PRINT ?')                          #GB
C3020 FORMAT(' --  NUMBER OF THE ELEMENT TO MODIFY ? ')                 #GB
C3030 FORMAT(' --  FIRST AND LAST ELEMENTS TO PRINT ?')                 #GB
C
 1000 FORMAT(' PARAMETRE D'' IMPRESSION                     (I)  IMPRE'/#F
     +       ' NUMERO DE NIVEAU DU MAILLAGE RESULTAT       (I)  NIVEAU'/#F
     +       ' NOMBRE D'' ELEMENTS DE LA PARTIE A MAILLER   (I)  NE')   #F
 1005 FORMAT(' --  IMPRE NIVEAU NE ?')                                  #F
 1006 FORMAT(' %% ERREUR CNVA3C :  NE = 0 (OUI-NON) ?')                 #F
 2000 FORMAT(3I6,T41,'$ IMPRE NIVEAU NE')                               #F
 1010 FORMAT(' PAR ELEMENT : SON TYPE                      (I)  NTYP'/  #F
     +       '  ( 2 POUTRE ,    3 TRIANGLE ,  4 QUADRANGLE '/           #F
     +       '    5 TETRAEDRE , 6 PENTAEDRE , 7 HEXAEDRE ) '/           #F
     +       '               LE NUMERO DE SON SOUS-DOMAINE (I)  NUDSD ')#F
 1020 FORMAT(' NUMERO DES    ',I6,' SOMMETS                (I)  NSI ')  #F
 1030 FORMAT(' REFERENCE DES ',I6,' ARETES                 (I)  NARI '/ #F
     +       ' REFERENCE DES ',I6,' FACES                  (I)  NFAI ') #F
 1040 FORMAT(' ** ELEMENT NUMERO : ',I6)                                #F
 1015 FORMAT(' --  NTYP NUDSD ? ')                                      #F
 1025 FORMAT(' --  ',I6,A,I6,A,I6,A)                                    #F
 2002 FORMAT(4I6,T41,'$ TYPE NUDSD NS1 NS2 ')                           #F
 2003 FORMAT(5I6,T41,'$ TYPE NUDSD NS1 NS2 NS3')                        #F
 2004 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 NS2 NS3 NS4')                    #F
 2006 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 ... NS6 '/2I6)                   #F
 2007 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 ... NS8'/4I6)                    #F
 2013 FORMAT(3I6,T41,'$ NAR1 NAR2 NAR3 ')                               #F
 2014 FORMAT(4I6,T41,'$ NAR1 NAR2 NAR3 NAR4 ')                          #F
 2015 FORMAT(6I6,T41,'$ NAR1 .... NAR6 ')                               #F
 2016 FORMAT(6I6,T41,'$ NAR1 .... NAR9 '/3I6)                           #F
 2017 FORMAT(6I6,T41,'$ NAR1 .... NAR12 '/6I6)                          #F
 2025 FORMAT(4I6,T41,'$ NFA1 .... NFA4 ')                               #F
 2026 FORMAT(5I6,T41,'$ NFA1 .... NFA5 ')                               #F
 2027 FORMAT(6I6,T41,'$ NFA1 .... NFA6 ')                               #F
 3000 FORMAT(' --  RESTER DANS LES DONNEES DE ''MANU'' (OUI-NON) ?'/    #F
     +       '     ( POUR LISTER MODIFIER OU ANNULER ) ')               #F
 3010 FORMAT(' --  ANNULER - MODIFIER - IMPRIMER ?')                    #F
 3020 FORMAT(' --  NUMERO DE L''ELEMENT A MODIFIER ?')                  #F
 3030 FORMAT(' --  PREMIER ET DERNIER ELEMENTS A IMPRIMER ?')           #F
C
      END
