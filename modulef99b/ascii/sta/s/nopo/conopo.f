      SUBROUTINE CONOPO(M,XM,NDIM,NE,NP,IADESC,IAREFS,IAREFA,IAREFF,
     +                  IACOOR,NFNOPO,NINOPO)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUIRE A LA MAIN UNE S.D. NOPO
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN  :
C  --
C   M,XM   : LE SUPER TABLEAU
C   NDIM   : DIMENSION DE L ESPACE
C   NE     : NOMBRE D' ELEMENT A CONSTRUIRE
C   NP     : NOMBRE DE SOMMETS
C   IADESC : ADRESSE DU TABLEAU DESCRIPTIF DE CHAQUE ELEMENT :
C            TYPE , SOUS-DOMAINES  ET NUMEROS DES SOMMETS
C   IAREFS : ADRESSE DU TABLEAU DE REFERENCE DES SOMMETS
C   IAREFA : ADRESSE DU TABLEAU DE REFERENCE DES ARETES
C   IAREFF : ADRESSE DU TABLEAU DE REFERENCE DES FACES ( SELON TYPE )
C   IACOOR : ADRESSE DU TABLEAU DES COORDONNEES DES SOMMETS
C   NF(NI)NOPO : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PL GEORGE INRIA 1983
C  ....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),MCNOPO(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                       NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                       NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      EQUIVALENCE (NENOPO,MCNOPO(1))
C
C    IMPRESSION DU TITRE ET DES PARAMETRES D'ENTREE
C    ----------------------------------------------
      IF (IMPRE.GT.0) WRITE (IMPRIM,1000) NTITRE
      IF (IMPRE.GE.2) WRITE (IMPRIM,1100) NDIM,NFNOPO,NINOPO
C
      CALL TUERSD(M,'NOPO',NINOPO,1)
      CALL INICSD(M,'NOPO',NINOPO,MCNOPO,19,NNOPO,IANOPO)
C
C    ADRESSAGE ET CHARGEMENT DE NOP0
C    -------------------------------
      LNOP0 = MAX0(LNOP0,32)
      CALL READRE(1,CHAR4(NNOP0),IANOP0,LNOP0,M,N)
      NTNOPO = 0
      CALL INTAB0('NOPO',NINOPO,NTNOPO,M(IANOP0))
C
C    ADRESSAGES  ET REMPLISSAGE PARTIEL DE NOP2
C    ------------------------------------------
      LNOP2 = MAX0(LNOP2,27)
      CALL READRE(1,CHAR4(NNOP2),IANOP2,LNOP2,M,N)
      DO 1 J=1,27
         M( IANOP2 + J - 1 ) = 0
    1 CONTINUE
      M( IANOP2     ) = NDIM
      NCOPNP   = 1
      M( IANOP2 + 3 ) = NCOPNP
      M( IANOP2 + 4 ) = NE
      M( IANOP2 + 14) = NP
      M( IANOP2 + 21) = NP
      M( IANOP2 + 22) = 2
      M( IANOP2 + 26) = 1
C
C    ADRESSAGE DE NOP3
C    -----------------
      LNOP3 = 0
C
C    ADRESSAGE ET REMPLISSAGE DE NOP4
C    --------------------------------
      LNOP4 = NDIM * NP
      CALL ALLOUE(M,CHAR4(NNOP4),LNOP4,2,IANOP4)
      CALL TRTATA(M(IACOOR),M(IANOP4),LNOP4)
C
C    ADRESSAGE ET REMPLISSAGE DE NOP5
C    --------------------------------
C      CALL MAXTAM(M,IANOP5,LNOP5)
C      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,N)
      CALL ALLMAX(M,CHAR4(NNOP5),LNOP5,1,IANOP5)
      NEPO  = 0
      NSEG  = 0
      NTRI  = 0
      NQUA  = 0
      NTET  = 0
      NPENT = 0
      NHEX  = 0
      NSUP  = 0
      NDSR  = 0
      NDSD  = 0
      NEF   = 0
      LONG5 = 0
      CALL CONOP5(M(IANOP5),LNOP5,NE,
     +            M(IADESC),M(IAREFS),M(IAREFA),M(IAREFF),
     +            LONG5,NDSR,NDSD,NEPO,NSEG,NTRI,NQUA,NTET,NPENT,NHEX,
     +            NSUP,NEF)
C
C    FIN DU REMPLISSAGE DE NOP2
C    --------------------------
      M( IANOP2 + 1 ) = NDSR
      M( IANOP2 + 2 ) = NDSD
      M( IANOP2 + 5 ) = NEPO
      M( IANOP2 + 6 ) = NSEG
      M( IANOP2 + 7 ) = NTRI
      M( IANOP2 + 8 ) = NQUA
      M( IANOP2 + 9 ) = NTET
      M( IANOP2 + 10) = NPENT
      M( IANOP2 + 11) = NHEX
      M( IANOP2 + 12) = NSUP
      M( IANOP2 + 13) = NEF
      M( IANOP2 + 23) = LPGDN(M(IANOP5),NE,NCOPNP)
      M( IANOP2 + 25) = LONG5
C
C    READRESSAGE DE NOP5
C    -------------------
      LNOP5 = LONG5
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LNOP5,M,N)
C
C    SAUVEGARDE
C    ----------
      CALL SDSAUV(M,'NOPO',NFNOPO,NINOPO,MCNOPO,19,NNOPO,IANOPO,
     +                     NMENOP)
      IF (IMPRE.GT.0) WRITE (IMPRIM,2000)
C
C1000 FORMAT (/1X,78('&')/' MODULE CONOPO : ',20A4/1X,78('&')/)         #GB
C1100 FORMAT(/' DIMENSION OF SPACE    ( NDIM )   :',I6,/,               #GB
C    +  ' D.S. NOPO FILE          ( NFNOPO ) :',I6,/,                   #GB
C    +  ' LEVEL OF D.S. NOPO      ( NINOPO ) :',I6)                     #GB
C2000 FORMAT (/1X,78('&')/' END OF MODULE CONOPO '/1X,78('&'))          #GB
C
 1000 FORMAT (1X,78('&')/' MODULE CONOPO : ',20A4/1X,78('&')/)          #F
 1100 FORMAT(' DIMENSION DE L'' ESPACE        ( NDIM )   :',I6,/,       #F
     +       ' FICHIER DE LA S.D.S. NOPO      ( NFNOPO ) :',I6,/,       #F
     +       ' NIVEAU  DE LA S.D.S. NOPO      ( NINOPO ) :',I6)         #F
 2000 FORMAT (1X,78('&')/' FIN DU MODULE CONOPO '/1X,78('&'))           #F
C
      END
