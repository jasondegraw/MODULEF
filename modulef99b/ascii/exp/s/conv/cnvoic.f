      SUBROUTINE CNVOIC(NOMSD,TYPESD,IOPT,NUMERO,X,Y,Z)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : INTERROGER UNE S.D. COOR
C   ---
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IN : NOMSD : NOM DU FICHIER CONTENANT LA S.D.
C   OUT : IOPT : TYPE DE LA RECHERCHE A EFFECTUEE
C         NUMERO :
C         X,Y    :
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
      IF ( OUINON(1:1) .EQ. '0' .OR.  OUINON(1:2) .EQ. 'CO'  .OR.
     +     OUINON(1:2) .EQ. 'TA'.OR.  OUINON(1:2) .EQ. 'GE') THEN
         IOPT = 1
      ELSE IF ( OUINON(1:1).EQ.'4' .OR. OUINON(1:2).EQ.'CO' ) THEN
         IOPT = 11
         WRITE (IMPRIM,122)
         CALL LIBENT(NUMERO)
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
C 100 FORMAT(//'  **  NOM DU FICHIER CONTENANT LA S.D. : ',A)           #GB
C 110 FORMAT(/'  --  INFORMATIONS ABOUT      : '/                       #GB
C    +       '      ARRAY   ''',A3,'2''    (0) , ',                     #GB
C    +       '      COORDINATES            (4) , ',/                    #GB
C    +       '      CONTENTS (IM',A4,')    (5) , ',                     #GB
C    +       '      END                    (7) . ')                     #GB
C 122 FORMAT('  --  POINT NUMBER             (NUMPOI) ?')               #GB
C 124 FORMAT('  --  LOCATION CLOSE TO THE POINT (X,Y) ?')               #GB
C 150 FORMAT('  --  PRINT PARAMETER          (IMPRE) ? ')               #GB
C
  100 FORMAT(//'  **  NOM DU FICHIER CONTENANT LA S.D. : ',A)           #F
  110 FORMAT(/'  --  INFORMATIONS SOUHAITEES : '/                       #F
     +       '      TABLEAU ''',A3,'2''    (0) , ',                     #F
     +       '      COORDONNEES       (4) , ',/                         #F
     +       '      CONTENU (IM',A4,')  (5) , ',                        #F
     +       '      FIN               (7) . ')                          #F
  122 FORMAT('  --  NUMERO DU POINT          (NUMPOI) ?')               #F
  124 FORMAT('  --  POSITION VOISINE DU POINT (X,Y)   ?')               #F
  150 FORMAT('  --  PARAMETRE D''IMPRESSION (IMPRE) ? ')                #F
C
      END
