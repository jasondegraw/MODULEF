      SUBROUTINE TRPOPO(XX,YY,NUMSD,NOP4,NP,IPOIN,IER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : POSITION D'UN POINT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : XX,YY,NUMSD,NOP4,NP
C  --
C       XX,YY : POSITION CHERCHEE
C       NUMSD : NUMERO DE LA BD TRAITEE ( DE 1 A 10 )
C       NOP4,NP
C  OUT : IPOIN
C  ---  IPOIN : NUMERO DU POINT CHERCHE ( LE PLUS PROCHE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  E. SALTEL  INRIA 1987
C  ...................................................................
      INTEGER PILE
      CHARACTER TEXTE*40
      DIMENSION POSIT(3),DIRECR(3)
      REAL NOP4(*)
C     COMMONS POUR LE TRACE
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      NDIM   = 2
C
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      X1 = XMIF(IFEN)
      X2 = XMAF(IFEN)
      Y1 = YMIF(IFEN)
      Y2 = YMAF(IFEN)
      CALL FENTR2(X1,X2,Y1,Y2)
      CALL FENTRI(X1,X2,Y1,Y2)
      NUMMA = PILE(NUMSD)
      X1 = XMIM(NUMSD,NUMMA)
      X2 = XMAM(NUMSD,NUMMA)
      Y1 = YMIM(NUMSD,NUMMA)
      Y2 = YMAM(NUMSD,NUMMA)
      CALL MASQU2(X1,X2,Y1,Y2)
      CALL MASQUI(X1,X2,Y1,Y2)
C     --------------------------------------------------------------
C     ---   CHERCHER LE POINT LE PLUS PROCHE DE XX,YY -> IPOIN   ---
C     --------------------------------------------------------------
C      X = NOP4(1)    OPTIM
C      Y = NOP4(2)
      DMIN = RINFO('GRAND')
      IER   = 1
      DO 1 I=1,NP
         X = NOP4( NDIM * I - 1 )
         Y = NOP4( NDIM * I     )
         DTEST = ( X - XX )*( X - XX ) + ( Y - YY )*( Y - YY )
         IF ( DTEST .LE. DMIN ) THEN
            IER   = 0
            IPOIN = I
            DMIN = DTEST
         END IF
    1 CONTINUE
C     ---   RESULTAT DE CETTE RECHERCHE :
      IF ( IER .EQ. 1 ) THEN
C        ---   PAS DE POINT RETROUVE :
         TEXTE = ' PAS DE POINT RETROUVE '
         IF ( ILANG.EQ.1 ) TEXTE = ' NO SUCH POINT         '
         WRITE (IMPRIM,*) TEXTE
         RETURN
      END IF
      END
