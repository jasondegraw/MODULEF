      SUBROUTINE COMILI(M,NFMILI,NIVMIL,NTAMIL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CREER LA S.D. MILI ( A PARTIR DE DONNEES LUES )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M      : SUPER TABLEAU
C  NFMILI : INDICATEUR DE SUPPORT DE LA S.D. MILI
C  NIVMIL : NUMERO DE NIVEAU DE LA S.D. MILI
C  NTAMIL : NOMBRE DE TABLEAUX ASSOCIES A RAJOUTER DANS LA S.D.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN   INRIA
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION  M(*),K(24),NZMILI(34)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALMILI/NEMILI,NMIL0,IAMIL0,LMIL0,NMIL1,IAMIL1,LMIL1,
     +                     NMIL2,IAMIL2,LMIL2,NMIL3,IAMIL3,LMIL3,
     +                     NMIL4,IAMIL4,LMIL4,NMIL5,IAMIL5,LMIL5,
     +                     NMIL6,IAMIL6,LMIL6,NMIL7,IAMIL7,LMIL7,
     +                     NMIL8,IAMIL8,LMIL8,NMIL9,IAMIL9,LMIL9,
     +                     NMILA,IAMILA,LMILA
      EQUIVALENCE (NMIL3,K(1)),(NEMILI,NZMILI(1))
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GE. 2 ) WRITE(IMPRIM,110) NFMILI,NIVMIL,NTAMIL
C
C    INITIALISER LE COMMON
C    ---------------------
      CALL INICSD(M,'MILI',NIVMIL,NZMILI,34,NCMILI,IACMIL)
      NMEMIL = 0
C
C    PREMIER TABLEAU
C    ---------------
      LMIL0 = 32
      CALL READRE(1,CHAR4(NMIL0),IAMIL0,LMIL0,M,NRET)
C
      CALL TRTATA(NX,M(IAMIL0),28)
      NOMSD = ICHAR4('MILI')
      M(IAMIL0+28) = NOMSD
      M(IAMIL0+29) = NIVMIL
      M(IAMIL0+30) = 0
      M(IAMIL0+31) = NTAMIL
C
C    LES TABLEAUX ASSOCIES
C    ---------------------
      IF(NTAMIL.NE.0) CALL COTASD(M,NTAMIL,NTAMIL,NMIL1,IAMIL1,LMIL1)
C
C    TABLEAU  MIL2
C    -------------
      LMIL2 = 8
      CALL READRE(1,CHAR4(NMIL2),IAMIL2,LMIL2,M,NRET)
      CALL LECTUT(1,M(IAMIL2),8)
C
C    TABLEAUX SUIVANTS
C    -----------------
      DO 2 I=1,8
         NEL = M(IAMIL2+I-1)
         IF ( NEL .EQ. 0 ) GO TO 2
         L   = 7 * NEL
         K(3*I) = MAX(K(3*I),L)
         CALL READRE(1,CHAR4(K(3*(I-1)+1)),K(3*(I-1)+2),K(3*I),M,NRET)
C       LECTURE DES VALEURS: DEUX CARTES PAR ELEMENT OU SOUS DOMAINE
C       ( SIX VALEURS)
         J = K(3*I-1)
         DO 3 KK=1,NEL
            CALL LECTU4(1,M(J),M(J+2),M(J+3),M(J+4))
            M(J+1) = 0
            IJ     = M(J+4)
            IF ( IJ .EQ. 1 ) THEN
               CALL LECTU1(4,M(J+5))
               CALL LECTU1(1,M(J+6))
                             ELSE
               CALL LECTU2(1,M(J+5),M(J+6))
            END IF
            J = J + 7
    3    CONTINUE
    2 CONTINUE
C
      CALL SDSAUV(M,'MILI',NFMILI,NIVMIL,NZMILI,34,NCMILI,IACMIL,
     +                          NMEMIL)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
C
C 100 FORMAT(1X,78('&')/' MODULE COMILI : ',20A4/1X,78('&')/)           #GB
C 110 FORMAT(' OUTPUT D.S. MILI   ( NFMILI AND NIMILI ) : ',2I6/        #GB
C    +       ' NUMBER OF ASSOCIATED TABLES   ( NTMILI) : ',I6/)         #GB
C 200 FORMAT(1X,78('&')/' END OF MODULE COMILI  '/1X,78('&')/)          #GB
C
  100 FORMAT(1X,78('&')/' MODULE COMILI : ',20A4/1X,78('&')/)           #F
  110 FORMAT(' S.D.S. MILI      ( NFMILI ET NIMILI ) : ',2I6/           #F
     +       ' NOMBRE DE TABLEAUX ASSOCIES ( NTMILI) : ',I6/)           #F
  200 FORMAT(1X,78('&')/' FIN DU MODULE COMILI  '/1X,78('&')/)          #F
C
      END
