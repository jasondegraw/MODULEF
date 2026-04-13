      SUBROUTINE TRNODE(ICAS,XX,YY,NUMSD,NOP2,NOP4,NOP5,KFLAG,IPOIN,
     +                  TARET,LONG,LARET,IER)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DEPLACER UN POINT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : ICAS,XX,YY,NUMSD,NOP2,NOP4,NOP5,KFLAG,IPOIN,LONG
C  --   ICAS : 1 : RECHERCHE DU POINT DE POSITION XX,YY
C              2 : MODIFICATION DU POINT IPOIN A LA POSITION XX,YY
C       XX,YY : POSITION CHERCHEE ( ICAS=1 ) , OU FINALE ( ICAS=2 )
C       NUMSD : NUMERO DE LA SD TRAITEE ( DE 1 A 10 )
C       NOP2,NOP4,NOP5 : NOTATIONS CANONIQUES
C       KFLAG(1:NP) : 1 POINT DU CONTOUR , 0 SINON
C       IPOIN : NUMERO DU POINT A MODIFIER ( ICAS = 2 )
C       LONG  : DIMENSION MAXIMALE DE TARET
C  OUT : IPOIN,TARET,LARET,IER
C  ---  IPOIN : NUMERO DU POINT CHERCHE ( ICAS = 1 )
C       TARET(4,LARET) : TABLEAU DES ARETES DE L'ETOILE DU POINT
C       LARET : NOMBRE D'ARETES DE CETTE ETOILE
C       IER   : 0 OK , 1 ERREUR ( ICAS .EQ. 1 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  E. SALTEL  INRIA 1986
C  ...................................................................
      DIMENSION NOP2(*),NOP5(*),KFLAG(*)
      INTEGER TARET(4,LONG),PILE
      CHARACTER TEXTE*40
      DIMENSION POSIT(3),DIRECR(3),NOPO(20),IFARET(2,12,2:9)
      REAL NOP4(*)
C     COMMONS POUR LE TRACE
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C     ---  IFARET : EXTREMITES DES ARETES ( SEGMENT , TRIANGLE ... )
      DATA IFARET/ 1, 2,  22*0,
     +             1, 2,  2, 3,  3, 1, 18*0,
     +             1, 2,  2, 3,  3, 4,  4, 1, 16*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 4,  3, 4, 12*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 5,  3, 6,  4, 5,
     +             5, 6,  6, 4, 6*0,
     +             1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,  3, 7,
     +             4, 8,  5, 6,  6, 7,  7, 8,  8, 5,
     +             24*0,
     +             1, 2,  2, 3,  20*0/
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      LARET  = 0
      NDIM   = NOP2(1)
      NCOPNP = NOP2(4)
      NE     = NOP2(5)
      NP     = NOP2(22)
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
      IF ( ICAS .EQ. 1 ) THEN
         X = NOP4(1)
         Y = NOP4(2)
         DMIN = ( X - XX )*( X - XX ) + ( Y - YY )*( Y - YY )
         IPOIN = 1
         IER   = 1
         DO 1 I=1,NP
           X = NOP4( NDIM * I - 1 )
           Y = NOP4( NDIM * I     )
           DTEST = ( X - XX )*( X - XX ) + ( Y - YY )*( Y - YY )
           IF ( DTEST .GT. DMIN ) THEN
              GO TO 1
           ELSE
              IER   = 0
              IPOIN = I
              DMIN = DTEST
           END IF
    1    CONTINUE
C     ---   RESULTAT DE CETTE RECHERCHE :
         IF ( IER .EQ. 1 ) THEN
C           ---   PAS DE POINT RETROUVE :
            TEXTE = ' PAS DE POINT RETROUVE '
            IF ( ILANG.EQ.1 ) TEXTE = ' NO SUCH POINT         '
            WRITE (IMPRIM,*) TEXTE
            RETURN
         ELSE
C           ---   LE POINT RETROUVE EST MODIFIABLE ? :
            X = NOP4( NDIM * IPOIN - 1 )
            Y = NOP4( NDIM * IPOIN     )
            IF ( KFLAG(IPOIN) .EQ. 1 ) THEN
               TEXTE = '+  NON MODIFIABLE '
               IF ( ILANG.EQ.1 ) TEXTE = '+  NO MOVABLE     '
               NBRE  = 17
               CALL TXT2D(TEXTE,NBRE,X,Y)
               IER   = 1
            ELSE
C              ---   METTRE UN * SUR LE POINT RETROUVE :
               CALL TXT2D('*',1,X,Y)
            END IF
         END IF
      ELSE
C        ------------------------------------------------------------
C        ---   VERIFIER QUE LA NOUVELLE POSITION EST OK           ---
C        ---   CONSTRUIRE LES ARETES A MODIFIER                   ---
C        ------------------------------------------------------------
         IER = 1
         IA  = 1
         NBRE = 0
C        ---   CHERCHER LES ELEMENTS CONTENANT LE POINT IPOIN :
         DO 5 I=1,NE
            IAEL = IA
            CALL CLNOIA(NCOPNP,NOP5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
            DO 2 K=1,NPO
               IF ( NOPO(K) .EQ. IPOIN ) GO TO 3
    2       CONTINUE
            GO TO 5
    3       CONTINUE
C           ---   L'ELEMENT I CONTIENT LE POINT IPOIN EN POSITION K
            CALL VERI23(NDIM,NCOPNP,NOP4,IPOIN,XX,YY,NOP5,IAEL,IER)
            IF ( IER .EQ. 1 ) THEN
               TEXTE = '+ MODIFICATION INCORRECTE'
               IF ( ILANG.EQ.1 ) TEXTE = '+ NOT COMPATIBLE MOVING  '
               NBRE  = 25
               CALL TXT2D(TEXTE,NBRE,XX,YY)
               LARET = 0
               RETURN
            END IF
C           ---   LES ARETES :
            NARET = NBAREG(NCGE)
            DO 4 J=1,NARET
               NS1 = IFARET(1,J,NCGE)
               NS2 = IFARET(2,J,NCGE)
               NS1 = NOPO(NS1)
               NS2 = NOPO(NS2)
               NBRE = NBRE + 1
               IF ( IAR .EQ. 0 ) THEN
                  NREFS = 0
               ELSE
                  NREFS = NOP5(IAR+J-1)
               END IF
C        ---   CONSTRUIRE LES ARETES DE L'ETOILE AINSI DEFINIE :
               TARET(1,NBRE) = NS1
               TARET(2,NBRE) = NS2
               TARET(3,NBRE) = NREFS
               TARET(4,NBRE) = 0
    4       CONTINUE
C           ---   STOCKER LE NUMERO DE L ELEMENT :
            TARET(4,NBRE) = I
    5    CONTINUE
         CALL TXT2D('*',1,XX,YY)
         LARET = NBRE
      END IF
      END
