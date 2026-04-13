      SUBROUTINE CNVAPC(M,XM,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOPO
C  ---    MOT CLE 'MANU'
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE  INRIA 1985
C  ...................................................................
      CHARACTER*68 TEXTE
      LOGICAL ITEST,ICONT,DETAIL
      DIMENSION M(*),XM(*)
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
C
C   MOT CLE 'MANU'
C   -------------
    1 IF ( DETAIL ) WRITE (IMPRIM,1000)
      WRITE (IMPRIM,2060)
      CALL LIBENT(IMPRE)
      CALL LIBENT(NIVEAU)
      CALL LIBENT(NE)
C
      IF ( NE .EQ. 0 ) THEN
         CALL REPONT(ILANG,ITEST,' %%  NE = 0                   ')
         IF ( ITEST ) RETURN
         GO TO 1
      END IF
C     --- ADRESSER UN TABLEAU  ---
      LONG = 12 * NE
      IATAB = 0
      CALL READRE(1,'AUX1',IATAB,LONG,M,IRET)
C
      IBACK = IBACK + 1
      WRITE(NFDATA,2070) IMPRE,NIVEAU,NE
      IF ( DETAIL ) WRITE (IMPRIM,1010)
      DO 10 J1 = 1,NE
         IA = IATAB + 12 * ( J1 - 1 )
         WRITE (IMPRIM,2080) J1
         WRITE (IMPRIM,2090)
         CALL LIBENT(NTYP)
         CALL LIBENT(NUDSD)
         M(IA  ) = NTYP
         M(IA+1) = NUDSD
         LONGS =  NBSOME(NTYP)
         LONGA =  NBARET(NTYP)
         M(IA+2) = LONGS
         M(IA+3) = LONGA
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,1020) LONGS
            IF ( NTYP.GE.3 .AND. NTYP.NE.9 ) WRITE (IMPRIM,1030) LONGA
         END IF
         IF ( NTYP .EQ. 1 ) THEN
            WRITE (IMPRIM,1025) 'NS1  ?'
            CALL LIBENT(M(IA+4))
         ELSE IF ( NTYP .EQ. 2 ) THEN
            WRITE (IMPRIM,1025) 'NS1  NS2  ?'
            CALL LIBENT(M(IA+4))
            CALL LIBENT(M(IA+5))
         ELSE IF ( NTYP .EQ. 3 ) THEN
            WRITE (IMPRIM,1025) 'NS1  NS2  NS3  NFA1 NFA2 NFA3  ?'
            DO 3 K=1,LONGS
               CALL LIBENT(M(IA+3+K))
    3       CONTINUE
            DO 4 K=1,LONGA
               CALL LIBENT(M(IA+3+LONGS+K))
    4       CONTINUE
         ELSE IF ( NTYP .EQ. 4 ) THEN
        WRITE (IMPRIM,1025) 'NS1  NS2  NS3  NS4  NFA1 NFA2 NFA3 NFA4  ?'
            DO 5 K=1,LONGS
               CALL LIBENT(M(IA+3+K))
    5       CONTINUE
            DO 6 K=1,LONGA
               CALL LIBENT(M(IA+3+LONGS+K))
    6       CONTINUE
         ELSE IF ( NTYP .EQ. 9 ) THEN
            WRITE (IMPRIM,1025) 'NS1  NS2  NS3  ?'
            DO 7 K=1,LONGS
               CALL LIBENT(M(IA+3+K))
    7       CONTINUE
         ELSE
            WRITE (IMPRIM,3000) NTYP
         END IF
   10 CONTINUE
C     --- CONTROLE  ---
   11 IF (ILANG .EQ. 1) THEN
        CALL REPONT(ILANG,ITEST,' -- REMAIN IN THIS KEYWORD    ')
      ELSE
        CALL REPONT(ILANG,ITEST,' --  RESTER DANS CE MOT-CLE   ')
      END IF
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
        IA = IATAB + 12 * ( NUM - 1 )
        WRITE (IMPRIM,1010)
        CALL LIBENT(M(IA))
        CALL LIBENT(M(IA+1))
        LONGS = NBSOME(M(IA))
        LONGA = NBARET(M(IA))
        M(IA+2) = LONGS
        M(IA+3) = LONGA
        WRITE (IMPRIM,1020) LONGS
        DO 12 K=1,LONGS
           CALL LIBENT(M(IA+3+K))
   12   CONTINUE
        IF ( LONGA .NE. 0 ) THEN
           WRITE (IMPRIM,1030) LONGA
           DO 13 K=1,LONGA
              CALL LIBENT(M(IA+3+LONGS+K))
   13      CONTINUE
        END IF
        GO TO 11
      ELSE IF ( TEXTE(1:1) .EQ. 'I' ) THEN
C       ---  IMPRIMER  ---
      DO 14 J=1,NE
         IA = IATAB + 12 * ( J - 1 )
         LONG = M(IA+2)
         LONG1 = M(IA+3)
         IF ( M(IA) .EQ. 1 ) THEN
         WRITE (IMPRIM,2001 ) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         ELSE IF ( M(IA) .EQ. 2 ) THEN
         WRITE (IMPRIM,2010 ) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         ELSE IF ( M(IA) .EQ. 3 ) THEN
         WRITE (IMPRIM,2020) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         WRITE (IMPRIM,2030) (M(IA+3+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 4 ) THEN
         WRITE (IMPRIM,2040) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         WRITE (IMPRIM,2050) (M(IA+3+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 9 ) THEN
         WRITE (IMPRIM,2020) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         END IF
   14 CONTINUE
        GO TO 11
      ELSE
C       ---  ERREUR  ---
        GO TO 11
      END IF
C     ---  REPORT  ---
   20 CONTINUE
      DO 21 J=1,NE
         IA = IATAB + 12 * ( J - 1 )
         LONG = M(IA+2)
         LONG1 = M(IA+3)
         IF ( M(IA) .EQ. 1 ) THEN
         WRITE (NFDATA,2001) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         ELSE IF ( M(IA) .EQ. 2 ) THEN
         WRITE (NFDATA,2010) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         ELSE IF ( M(IA) .EQ. 3 ) THEN
         WRITE (NFDATA,2020) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         WRITE (NFDATA,2030) (M(IA+3+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 4 ) THEN
         WRITE (NFDATA,2040) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         WRITE (NFDATA,2050) (M(IA+3+LONG+K),K=1,LONG1)
         ELSE IF ( M(IA) .EQ. 9 ) THEN
         WRITE (NFDATA,2020) M(IA),M(IA+1),(M(IA+3+K),K=1,LONG)
         END IF
         IBACK = 0
   21 CONTINUE
C
      CALL TUER('AUX1',M)
C
C1000 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL NUMBER OF THE RESULTING MESH          (I)  NIVEAU'/#GB
C    +       ' NUMBER OF ELEMENTS OF THE AREA TO MESH      (I)  NE')    #GB
C1010 FORMAT(' PER ELEMENT : ITS TYPE                      (I)  NTYP'/  #GB
C    +       ' ( 1 POINT , 2 SEGMENT , 3 TRIANGLE , 4 QUADRANGLE ...) '/#GB
C    +      '                       ITS SUB-DOMAIN NUMBER  (I)  NUDSD ')#GB
C1020 FORMAT(' NUMBER OF THE ',I6,' VERTICES               (I)  NSI ')  #GB
C1030 FORMAT(' REFERENCE OF THE ',I6,'EDGES                (I)  NFAI ') #GB
C1025 FORMAT(' --  ',A)                                                 #GB
C2001 FORMAT(3I6,T41,'$ TYPE NUDSD NS1 ')                               #GB
C2010 FORMAT(4I6,T41,'$ TYPE NUDSD NS1 NS2')                            #GB
C2020 FORMAT(5I6,T41,'$ TYPE NUDSD NS1 NS2 NS3')                        #GB
C2030 FORMAT(3I6,T41,'$ NFA1 NFA2 NFA3 ')                               #GB
C2040 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 NS2 NS3 NS4')                    #GB
C2050 FORMAT(4I6,T41,'$ NFA1 NFA2 NFA3 NFA4 ')                          #GB
C2060 FORMAT(' --  IMPRE NIVEAU NE ?'  )                                #GB
C2070 FORMAT(3I6,T41,'$ IMPRE NIVEAU NE' )                              #GB
C2080 FORMAT(' ** ELEMENT NUMBER : ',I6)                                #GB
C2090 FORMAT(' --  NTYP NUDSD ? ')                                      #GB
C3000 FORMAT(' %% ERROR CNVAPC : NCGE = ',I6,' IMPOSSIBLE '  )          #GB
C3010 FORMAT(' --  DELETE - MODIFY - PRINT ?' )                         #GB
C3020 FORMAT(' --  NUMBER OF THE ELEMENT TO MODIFY ?' )                 #GB
C                                                                       #GB
C
 1000 FORMAT(' PARAMETRE D''IMPRESSION                      (I)  IMPRE'/#F
     +       ' NUMERO DE NIVEAU DU MAILLAGE RESULTAT       (I)  NIVEAU'/#F
     +       ' NOMBRE D''ELEMENTS DE LA PARTIE A MAILLER    (I)  NE')   #F
 1010 FORMAT(' PAR ELEMENT : SON TYPE                       (I)  NTYP'/ #F
     +       ' ( 1 POINT , 2 SEGMENT , 3 TRIANGLE , 4 QUADRANGLE ...) '/#F
     +      '               LE NUMERO DE SON SOUS-DOMAINE  (I)  NUDSD ')#F
 1020 FORMAT(' NUMERO DES    ',I6,' SOMMETS                 (I)  NSI ') #F
 1030 FORMAT(' REFERENCE DES ',I6,' ARETES                  (I)  NFAI ')#F
 1025 FORMAT(' --  ',A)                                                 #F
 2001 FORMAT(3I6,T41,'$ TYPE NUDSD NS1 ')                               #F
 2010 FORMAT(4I6,T41,'$ TYPE NUDSD NS1 NS2')                            #F
 2020 FORMAT(5I6,T41,'$ TYPE NUDSD NS1 NS2 NS3')                        #F
 2030 FORMAT(3I6,T41,'$ NFA1 NFA2 NFA3 ')                               #F
 2040 FORMAT(6I6,T41,'$ TYPE NUDSD NS1 NS2 NS3 NS4')                    #F
 2050 FORMAT(4I6,T41,'$ NFA1 NFA2 NFA3 NFA4 ')                          #F
 2060 FORMAT(' --  IMPRE NIVEAU NE ?'  )                                #F
 2070 FORMAT(3I6,T41,'$ IMPRE NIVEAU NE' )                              #F
 2080 FORMAT(' ** ELEMENT NUMERO : ',I6)                                #F
 2090 FORMAT(' --  NTYP NUDSD ? ')                                      #F
 3000 FORMAT(' %% ERREUR CNVAPC : NCGE = ',I6,' IMPOSSIBLE '  )         #F
 3010 FORMAT(' --  ANNULER - MODIFIER - IMPRIMER ?' )                   #F
 3020 FORMAT(' --  NUMERO DE L''ELEMENT A MODIFIER ?' )                 #F
                                                                        #F
C
      END
