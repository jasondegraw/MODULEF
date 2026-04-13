      SUBROUTINE CNVINV(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  PROGRAMME CNVINV  ( AAINVERD INVERW )
C                  ----------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE INVERD
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : INRIA 1986
C  ...................................................................
      CHARACTER*72 NOMFIC
      DIMENSION M(*)
      DOUBLE PRECISION AIJ
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
C ---   AFFECTATION DU FICHIER DES DONNEES
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT(NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
      WRITE (IMPRIM,120)
      CALL LIBENT(N)
      WRITE(NFDATA,200) N
      WRITE(IMPRIM,130)
      CALL LIBENT(NTYPE)
      WRITE(NFDATA,201) NTYPE
      IF(NTYPE .EQ. 1) THEN
        DO 4 I = 1 , N
        DO 3 J = I , N
          WRITE(IMPRIM,140) I,J
          CALL LIBRDP( AIJ )
          WRITE(NFDATA,202) AIJ,I,J
    3   CONTINUE
    4   CONTINUE
      ELSE IF(NTYPE .EQ. 2) THEN
        DO 6 I = 1 , N-1
        DO 5 J = I+1 , N
          WRITE(IMPRIM,140) I,J
          CALL LIBRDP( AIJ )
          WRITE(NFDATA,202) AIJ,I,J
    5   CONTINUE
    6   CONTINUE
      ELSE IF(NTYPE .EQ. 3) THEN
        DO 8 I = 1 , N
        DO 7 J = 1 , N
          WRITE(IMPRIM,140) I,J
          CALL LIBRDP( AIJ )
          WRITE(NFDATA,202) AIJ,I,J
    7   CONTINUE
    8   CONTINUE
      END IF
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION OF ',             #GB
C    +                 ' INVERD',/,79('*'),/)                           #GB
C 110 FORMAT(' -- NAME OF DATA FILE TO CREATE ?')                       #GB
C 120 FORMAT(' --> ORDER OF THE MATRIX ? ' )                            #GB
C 130 FORMAT(' --> SYMMETRIC (1); NON-SYMMETRIC (2); GENERAL ',         #GB
C    +       '(3) ?' )                                                  #GB
C 140 FORMAT(' --> ROW ',I6,' COLUMN ',I6)                              #GB
C 200 FORMAT(I6,T30,'$ ORDER OF THE MATRIX ')                           #GB
C 201 FORMAT(I6,T30,'$ SYMMETRIC 1 ; ANON-SYMMETRIC 2 ; GENERAL ',      #GB
C    +       '3 ?')                                                     #GB
C 202 FORMAT(1X,D15.7,T30,'$ ROW ',I5,' COLUMN ',I5)                    #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE',    #F
     +                 ' INVERD',/,79('*'),/)                           #F
  110 FORMAT(' -- NOM DU FICHIER A CREER ?')                            #F
  120 FORMAT(' --> ORDRE DE LA MATRICE ? ' )                            #F
  130 FORMAT(' --> SYMETRIQUE (1); ANTISYMETRIQUE (2); GENERALE ',      #F
     +       '(3) ?' )                                                  #F
  140 FORMAT(' --> LIGNE ',I6,' COLONNE ',I6)                           #F
                                                                        #F
  200 FORMAT(I6,T30,'$ ORDRE DE LA MATRICE ')                           #F
  201 FORMAT(I6,T30,'$ SYMETRIQUE 1 ; ANTISYMETRIQUE 2 ; GENERALE ',    #F
     +       '3 ?')                                                     #F
  202 FORMAT(1X,D15.7,T30,'$ LIGNE ',I5,' COLONNE ',I5)                 #F
C
      END
