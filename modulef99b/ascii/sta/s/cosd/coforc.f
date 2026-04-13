      SUBROUTINE COFORC(M,NFFORC,NIVFOR,NTAFOR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CREER LA S.D. FORC ( A PARTIR DE DONNEES LUES )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  ---
C  M      : LE SUPER TABLEAU
C  NFFORC : INDICATEUR DE SUPPORT DE LA S.D. FORC
C  NIVFOR : NUMERO DE NIVEAU DE LA S.D. FORC
C  NTAFOR : NOMBRE DE TABLEAUX ASSOCIES A RAJOUTER DANS LA S.D.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN   INRIA
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),K(24),NZFORC(34)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALFORC/NEFORC,NFOR0,IAFOR0,LFOR0,NFOR1,IAFOR1,LFOR1,
     +                     NFOR2,IAFOR2,LFOR2,NFOR3,IAFOR3,LFOR3,
     +                     NFOR4,IAFOR4,LFOR4,NFOR5,IAFOR5,LFOR5,
     +                     NFOR6,IAFOR6,LFOR6,NFOR7,IAFOR7,LFOR7,
     +                     NFOR8,IAFOR8,LFOR8,NFOR9,IAFOR9,LFOR9,
     +                     NFORA,IAFORA,LFORA
      EQUIVALENCE (NFOR3,K(1)),(NEFORC,NZFORC(1))
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GE. 2 ) WRITE(IMPRIM,110) NFFORC,NIVFOR,NTAFOR
C
C    INITIALISER LE COMMON
C    ---------------------
      CALL INICSD(M,'FORC',NIVFOR,NZFORC,34,NCFORC,IACFOR)
      NMEFOR = 0
C
C    PREMIER TABLEAU
C    ---------------
      LFOR0 = 32
      CALL READRE(1,CHAR4(NFOR0),IAFOR0,LFOR0,M,NRET)
C
      CALL TRTATA(NX,M(IAFOR0),28)
      NOMSD = ICHAR4('FORC')
      M(IAFOR0+28) = NOMSD
      M(IAFOR0+29) = NIVFOR
      M(IAFOR0+30) = 0
      M(IAFOR0+31) = NTAFOR
C
C    LES TABLEAUX ASSOCIES
C    ---------------------
      IF(NTAFOR.NE.0) CALL COTASD(M,NTAFOR,NTAFOR,NFOR1,IAFOR1,LFOR1)
C
C    TABLEAU  FOR2
C    -------------
      LFOR2 = 9
      CALL READRE(1,CHAR4(NFOR2),IAFOR2,LFOR2,M,NRET)
      CALL LECTU1(1,M(IAFOR2+8))
      CALL LECTUT(1,M(IAFOR2),8)
C
C    TABLEAUX SUIVANTS
C    -----------------
      DO 2 I=1,8
         NEL = M(IAFOR2+I-1)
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
      CALL SDSAUV(M,'FORC',NFFORC,NIVFOR,NZFORC,34,NCFORC,IACFOR,
     +                          NMEFOR)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
C
C 100 FORMAT(1X,78('&')/' MODULE COFORC : ',20A4/1X,78('&')/)           #GB
C 110 FORMAT(' OUTPUT D.S. FORC  ( NFFORC AND NIFORC ) : ',2I6/         #GB
C    +       ' NUMBER OF ASSOCIATED TABLES   ( NTFORC) : ',I6/)         #GB
C 200 FORMAT(1X,78('&')/' END OF MODULE COFORC  '/1X,78('&')/)          #GB
C
  100 FORMAT(1X,78('&')/' MODULE COFORC : ',20A4/1X,78('&')/)           #F
  110 FORMAT(' S.D.S. FORC      ( NFFORC ET NIFORC ) : ',2I6/           #F
     +       ' NOMBRE DE TABLEAUX ASSOCIES ( NTFORC) : ',I6/)           #F
  200 FORMAT(1X,78('&')/' FIN DU MODULE COFORC  '/1X,78('&')/)          #F
C
      END
