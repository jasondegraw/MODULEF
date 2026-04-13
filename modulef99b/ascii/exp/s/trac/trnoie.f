      SUBROUTINE TRNOIE(IENUM,ITYNUM,NUMERO,XG,YG,DX,DY,NPO,NOPO,
     +                  IAPO,NOP2,NREF,COOR4,NNO,NONO,IANO,NCGE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER DES NUMEROS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IENUM : 0 RIEN , 1 ELEMENT , 2 POINT , 3 NOEUD , 4 SOUS DOMAINE
C          5 REF  , 6 REF POINT , 7 REF NOEUD , 8 REF ARETE
C  ITYNUM : 0 TOUT OU NUMERO A CONSIDERER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE INRIA 1986
C  ...................................................................
      INTEGER NOPO(*),IAPO(*),NREF(*),NONO(*),IANO(*),NOP2(*)
      REAL COOR4(*)
      IF ( IENUM .EQ. 0 ) RETURN
      NDIM = NOP2(1)
      NCOPNP = NOP2(4)
      N1   = NOP2(16)
      ISET = NOP2(17)
      ISEQ = NOP2(18)
      ALF = FLOAT(N1) + 1.
      KS  = NBSOME(NCGE)
      IF ( IENUM .EQ. 1 ) THEN
C        ---   NUMERO DES ELEMENTS   ---
         CALL TRNONU(NUMERO,IENUM,XG,YG,DX,DY)
         RETURN
      END IF
      IF ( IENUM .EQ. 2  .OR.  IENUM .EQ. 5  .OR.  IENUM .EQ. 6 ) THEN
C        ---   NUMEROS DES POINTS OU LEUR REFERENCE  ---
         IENUMS = IENUM
         DO 1 I=1,NPO
            NUM = NOPO(I)
            IF ( IAPO(NUM) .EQ. 1000000 ) THEN
               IAPO(NUM) = NUM
               IX = NDIM * ( NUM - 1 ) + 1
               IY = NDIM * ( NUM - 1 ) + 2
               IF ( IENUM .EQ. 6  .OR.  IENUM .EQ. 5 ) THEN
                  IENUMS = 6
                  NUMERO = NREF(I)
                  IF ( NUMERO .EQ. 0 ) GO TO 1
                  IF ( ITYNUM .NE. 0 ) THEN
                     IF ( NUMERO .NE. ITYNUM ) GO TO 1
                  END IF
               ELSE
                  NUMERO = NUM
               END IF
               CALL TRNONU(NUMERO,IENUMS,COOR4(IX),COOR4(IY),DX,DY)
            END IF
    1    CONTINUE
      END IF
      IF ( IENUM .EQ. 3 .OR. IENUM .EQ. 7 .OR. IENUM .EQ. 5 ) THEN
C        ---   NUMEROS DES NOEUDS ET LEUR REFERENCE   ---
         DXS = DX
         DYS = DY
         DX  = DX / MAX( FLOAT(N1),1. )
         DY  = DY / MAX( FLOAT(N1),1. )
C        NBRE DE NOEUDS SUR LES ARETES , ET INTERNES , RESTE :
         NBNARE = N1 * NBAREG(NCGE)
         IF ( NCGE .EQ. 3 ) THEN
            NBNINT = ISET
         ELSE IF ( NCGE .EQ. 4 ) THEN
            NBNINT = ISEQ
         ELSE
            NBNINT = 0
         END IF
         NBNRES = NNO - NBNARE - NBNINT
         DO 2 I=1,NNO
            NUM = NONO(I)
            IF ( IANO(NUM) .EQ. 1000000 ) THEN
               IANO(NUM) = NUM
               IF ( NCOPNP .EQ. 1 ) THEN
C                 ---  NOEUDS = SOMMETS :
                  IX = NDIM * ( NUM - 1 ) + 1
                  IY = NDIM * ( NUM - 1 ) + 2
                  IF ( IENUM .EQ. 7 .OR.  IENUM .EQ. 5 ) THEN
                     NUMERO = NREF(I)
                     IF ( NUMERO .EQ. 0 ) GO TO 2
                     IF ( ITYNUM .NE. 0 ) THEN
                        IF ( NUMERO .NE. ITYNUM ) GO TO 2
                     END IF
                  ELSE
                     NUMERO = NUM
                  END IF
                  IF(IENUM.EQ.5)THEN
                    CALL TRNONU(NUMERO,7,COOR4(IX),COOR4(IY),DX,DY)
                  ELSE
                    CALL TRNONU(NUMERO,IENUM,COOR4(IX),COOR4(IY),DX,DY)
                  ENDIF
               ELSE
C                 ---   NOEUDS = SOMMETS ET PLUS OU AUTRES :
                  IF ( I .LE. NBNRES ) THEN
C                    ---  NOEUDS SOMMETS       :
                     NUMERO = NREF(I)
                     NUM1   = NOPO(I)
                     IX1 = NDIM * ( NUM1 - 1 ) + 1
                     IY1 = NDIM * ( NUM1 - 1 ) + 2
                     XXX = COOR4(IX1)
                     YYY = COOR4(IY1)
                  ELSE IF ( I .LE.  NBNRES + NBNARE ) THEN
C                    ---  NOEUDS ARETES        :
                     J = ( I - NBNRES + N1 - 1 ) / N1
                     NUMERO = NREF( J + KS )
                     BET  = FLOAT ( I - NBNRES-(J-1)*N1 )
                     NUM1 = NOPO(J)
                     IX1  = NDIM * ( NUM1 - 1 ) + 1
                     IY1  = NDIM * ( NUM1 - 1 ) + 2
                     J1   = J + 1
                     IF ( J1 .GT. NPO ) J1 = 1
                     NUM2 = NOPO(J1)
                     IX2  = NDIM * ( NUM2 - 1 ) + 1
                     IY2  = NDIM * ( NUM2 - 1 ) + 2
                     XXX  = COOR4(IX1)
     +                    + BET * ( COOR4(IX2) - COOR4(IX1) ) / ALF
                     YYY  = COOR4(IY1)
     +                    + BET * ( COOR4(IY2) - COOR4(IY1) ) / ALF
                  ELSE
C                    ---  NOEUDS INTERNES ( TOUS AU CENTRE )     :
                     NUMERO = 0
                     XXX = XG
                     YYY = YG
                  END IF
                  IF ( IENUM .EQ. 5  .OR.  IENUM .EQ. 7 ) THEN
                     IF ( NUMERO  .EQ. 0 ) GO TO 2
                     IF ( ITYNUM .NE. 0 ) THEN
                        IF ( NUMERO .NE. ITYNUM ) GO TO 2
                     END IF
                  ELSE
                     NUMERO = NUM
                  END IF
                  IF(IENUM.EQ.5)THEN
                    CALL TRNONU(NUMERO,7,XXX,YYY,DX,DY)
                  ELSE
                    CALL TRNONU(NUMERO,IENUM,XXX,YYY,DX,DY)
                  ENDIF
               END IF
            END IF
    2    CONTINUE
         DX = DXS
         DY = DYS
      END IF
      IF ( IENUM .EQ. 4 ) THEN
C        ---   SOUS-DOMAINE   ---
         IF ( ITYNUM .EQ. 0 ) THEN
            CALL TRNONU(NUMERO,IENUM,XG,YG,DX,DY)
         ELSE
            IF ( NUMERO .EQ. ITYNUM ) THEN
               CALL TRNONU(NUMERO,IENUM,XG,YG,DX,DY)
            END IF
         END IF
      END IF
      END
