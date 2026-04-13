      SUBROUTINE CCAMAT(M,RAPORT,NFAMAE,NIAMAE,NFAMAS,NIAMAS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : COMPRIMER LA S.D.E. AMAT EN GARDANT LES SEULS COEFFICIENTS
C ---   A(IJ) TELS QUE ABS(A(I,J)) >= RAPORT * ABS(A(I,I)) I=1,...,NTDL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU
C RAPORT : RAPPORT DETERMINANT L ELIMINATION OU NON DES  COEFFICIENTS
C NF(NI)SD : FICHIER ET NIVEAU DE LA S.D.E. ET DE LA S.D.S AMAT (>=0)
C NON SAUVEGARDE DE LA S.D.S.   SI LA S.D.E. EST DIAGONALE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA DECEMBRE 1979
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZAMAT(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LAMAT0,NAMAT1,IAMAT1,LAMAT1,
     +                     NAMAT2,IAMAT2,LAMAT2,NAMAT3,IAMAT3,LAMAT3,
     +                     NAMAT4,IAMAT4,LAMAT4,NAMAT5,IAMAT5,LAMAT5,
     +                     NAMAT6,IAMAT6,LAMAT6
      EQUIVALENCE (NEAMAT,NZAMAT(1))

C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) RAPORT,NFAMAE,
     +                    NIAMAE,NFAMAS,NIAMAS
C
C     RESTAURATION DE LA S.D.E. AMAT
C     ------------------------------
      CALL SDREST(M,'AMAT',NFAMAE,NIAMAE,NZAMAT,22,
     +            NCAMAE,ICAMAE)
      IF(NFAMAE.GT.0) READ(NFAMAE) LE,(M(IAMAT6-1+I),I=1,LE)
C
C     GENERATION DE LA S.D.S. AMAT
C     ----------------------------
      IF ( NIAMAE .NE. NIAMAS ) THEN
      CALL COPISD(M,'AMAT',7,NIAMAE,NCAMAE,ICAMAE,NIAMAS,NCAMAS,ICAMAS)
      CALL INICSD(M,'AMAT',NIAMAS,NZAMAT,22,NCAMAS,ICAMAS)
      ELSE
         NCAMAS = NCAMAE
         ICAMAS = ICAMAE
      END IF
C
      NTDL = M(IAMAT2)
      NTY  = M(IAMAT2+1)
      NCODSA = M(IAMAT2+5)
      LE     = NTDL * (1 + NTY / 5)
      IF(NCODSA .EQ. 0) GOTO 7
C
      IF(NTY .GE. 5) GOTO 3
      CALL CCAMAR(RAPORT,NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),LE)
      GOTO 4
    3 CALL CCAMAD(RAPORT,NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),LE)
C
C     MISE A JOUR DE AMAT2
C     --------------------
    4 IF(IMPRE.NE.0) WRITE (IMPRIM,120) LE
      LE = M(IAMAT4 + NTDL)
      I  = M(IAMAT2 + 1   ) / 5 + 1
      M(IAMAT2 + 2) = LE
      LAMAT5 = LE
      CALL ADRESS(1,CHAR4(NAMAT5),IAMAT5,LAMAT5,M)
      LAMAT6 = LE * I
      CALL ADRESS(NTY,CHAR4(NAMAT6),IAMAT6,LAMAT6,M)
      M(IAMAT2 + 3) = LE * (I + 1)
      LE = LE * I
C
C     SAUVEGARDE DE LA S.D.S. AMAT
C     ----------------------------
    7 CALL SDSAUV(M,'AMAT',NFAMAS,NIAMAS,NZAMAT,22,NCAMAS,ICAMAS,
     +                     I)
      IF(NFAMAS.GT.0) WRITE(NFAMAS) LE,(M(IAMAT6-1+I),I=1,LE)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,140)
C
C 100 FORMAT(1X,78('&')/' MODULE CCAMAT : ',20A4)                       #GB
C 110 FORMAT(' COMPRESSION RATIO       (RAPORT) : ',G13.6,/,            #GB
C    +       ' I.D.S AMAT  (NFAMAT AND NIAMAT ) : ',2I6,/,              #GB
C    +       ' O.D.S. AMAT (NFAMAT AND NIAMAT ) : ',2I6)                #GB
C 140 FORMAT(' END OF MODULE CCAMAT ',/,1X,78('&'))                     #GB
C 120 FORMAT(' NUMBER OF COEFFICIENTS ELIMINATED : ',I10/)              #GB
C
  100 FORMAT(1X,78('&')/' MODULE CCAMAT : ',20A4/1X,78('&'),/)          #F
  110 FORMAT(' RAPPORT DE COMPRESSION (RAPORT) : ',G13.6,/,             #F
     +       ' S.D.E. AMAT (NFAMAT ET NIAMAT ) : ',2I6,/,               #F
     +       ' S.D.S. AMAT (NFAMAT ET NIAMAT ) : ',2I6)                 #F
  140 FORMAT(1X,78('&')/' FIN DU MODULE CCAMAT ',/,1X,78('&'))          #F
  120 FORMAT(' NOMBRE DE COEFFICIENTS ELIMINES : ',I10/)                #F
C
      END
