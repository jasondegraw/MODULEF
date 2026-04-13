      SUBROUTINE CNVOIB(NOMSD,TYPESD,IOPT,NUMERO)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : INTERROGER UNE S.D. B
C   ---
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IN : NOMSD : NOM DU FICHIER CONTENANT LA S.D.
C   OUT : IOPT : TYPE DE LA RECHERCHE A EFFECTUEE
C         NUMERO :
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMSD
      CHARACTER*4 CHAR4,OUINON,TYPESD
      LOGICAL ITEST,ISORT
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100) NOMSD
    1 CONTINUE
      WRITE (IMPRIM,110) TYPESD(1:3),TYPESD(1:4)
      CALL LIBMAJ(OUINON)
      IF ( OUINON(1:1) .EQ. '0' .OR.  OUINON(1:2) .EQ. 'GE') THEN
         IOPT = 1
      ELSE IF ( OUINON(1:1).EQ.'2' .OR. OUINON(1:2).EQ.'SO' ) THEN
         IOPT = 5
         WRITE (IMPRIM,122)
         CALL LIBENT(NUMERO)
      ELSE IF ( OUINON(1:1).EQ.'4' .OR. OUINON(1:2).EQ.'EX' ) THEN
         IOPT = 10
         WRITE (IMPRIM,121)
         CALL LIBENT(NUMERO)
         WRITE (IMPRIM,123)
         CALL LIBENT(ICHOIX)
         IOPT = 0
         IF ( ICHOIX .EQ. 1 )   IOPT = 2
         IF ( ICHOIX .EQ. - 1 ) IOPT = 3
         IF ( ICHOIX .EQ. 0 )   IOPT = 4
      ELSE IF ( OUINON(1:1).EQ.'5' .OR. OUINON(1:3).EQ.'CON' .OR.
     +          OUINON(1:2).EQ.'IM' ) THEN
         IOPT = - 1
         WRITE (IMPRIM,150)
         CALL LIBENT(NUMERO)
      ELSE IF ( OUINON(1:1).EQ.'7' .OR. OUINON(1:2).EQ.'FI' .OR.
     +          OUINON(1:1).EQ.'F' .OR. OUINON(1:2).EQ.'EN') THEN
         IOPT = 0
      ELSE
         GO TO 1
      END IF
C
C 100 FORMAT(//'  **  NAME OF THE FILE STORING THE D.S.: ',A)           #GB
C 110 FORMAT(/'  --  INFORMATION ABOUT      : '/                        #GB
C    +       '      ARRAY   ''',A3,'2''    (0) , ',                     #GB
C    +       '      SOLUTION               (2) , ',/                    #GB
C    +       '      EXTREMA                (4) , ',                     #GB
C    +       '      CONTENTS (IM',A4,')    (5) , ',/                    #GB
C    +       '      END                    (7) . ')                     #GB
C 121 FORMAT('  --  NUMBER OF NODES         (NUMBER) ?')                #GB
C 123 FORMAT('  --  MAXI : 1 -- MINI : - 1 -- MAXI ABS : 0 ? ')         #GB
C 122 FORMAT('  --  NODE NUMBER             (NUMPOI) ?')                #GB
C 150 FORMAT('  --  PRINT PARAMETER (IMPRE) ? ')                        #GB
C
  100 FORMAT(//'  **  NOM DU FICHIER CONTENANT LA S.D. : ',A)           #F
  110 FORMAT(/'  --  INFORMATIONS SOUHAITEES : '/                       #F
     +       '      TABLEAU ''',A3,'2''    (0) , ',                     #F
     +       '      SOLUTION          (2) , ',/                         #F
     +       '      EXTREMA           (4) , ',                          #F
     +       '      CONTENU (IM',A4,')  (5) , ',/                       #F
     +       '      FIN               (7) . ')                          #F
  121 FORMAT('  --  NOMBRE DE NOEUDS         (NOMBRE) ?')               #F
  123 FORMAT('  --  MAXI : 1 -- MINI : - 1 -- MAXI ABS : 0 ? ')         #F
  122 FORMAT('  --  NUMERO DU NOEUD          (NUMPOI) ?')               #F
  150 FORMAT('  --  PARAMETRE D''IMPRESSION (IMPRE) ? ')                #F
C
      END
