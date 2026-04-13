      SUBROUTINE TRNOI3(IENUM,ITYNUM,NUMERO,XG,YG,ZG,DX,DY,DZ,NPO,NOPO,
     +                  IAPO,NREF,COOR4,REMPLI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER DES NUMEROS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IENUM : 0 RIEN , 1 ELEMENT , 2 POINT , 3 NOEUD , 4 SOUS DOMAINE
C          5 REF  , 6 REF POINT , 7 REF NOEUD , 8 REF ARETE , 9 REF FACE
C  ITYNUM : 0 TOUT OU NUMERO A CONSIDERER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE INRIA 1986
C  ...................................................................
      INTEGER NOPO(20),IAPO(*),NREF(26)
      REAL COOR4(*)
      LOGICAL REMPLI
      IF ( IENUM .EQ. 0 ) RETURN
      NDIM = 3
      IF ( IENUM .EQ. 1 ) THEN
C        ---   NUMERO DES ELEMENTS   ---
         CALL TRNON3(NUMERO,IENUM,XG,YG,ZG,DX,DY,DZ,REMPLI)
         RETURN
      END IF
      IF ( IENUM .EQ. 2  .OR.  IENUM .EQ. 5  .OR.  IENUM .EQ. 6
     +   .OR. IENUM .EQ. 3  .OR.  IENUM .EQ. 7 ) THEN
C        ---   NUMEROS DES POINTS OU LEUR REFERENCE  ---
         IENUMS = IENUM
         DO 1 I=1,NPO
            NUM = NOPO(I)
            IF ( IAPO(NUM) .EQ. 1000000 ) THEN
               IAPO(NUM) = NUM
               IX = NDIM * ( NUM - 1 ) + 1
               IY = NDIM * ( NUM - 1 ) + 2
               IZ = NDIM * ( NUM - 1 ) + 3
               IF (IENUM.EQ.6 .OR. IENUM.EQ.5 .OR. IENUM.EQ.7) THEN
                  IENUMS = 6
                  NUMERO = NREF(I)
                  IF ( NUMERO .EQ. 0 ) GO TO 1
                  IF ( ITYNUM .NE. 0 ) THEN
                     IF ( NUMERO .NE. ITYNUM ) GO TO 1
                  END IF
               ELSE
                  NUMERO = NUM
               END IF
               CALL TRNON3(NUMERO,IENUMS,COOR4(IX),COOR4(IY),COOR4(IZ),
     +                     DX,DY,DZ,REMPLI)
            END IF
    1    CONTINUE
      END IF
      IF ( IENUM .EQ. 4 ) THEN
C        ---   SOUS-DOMAINE   ---
         IF ( ITYNUM .EQ. 0 ) THEN
            CALL TRNON3(NUMERO,IENUM,XG,YG,ZG,DX,DY,DZ,REMPLI)
         ELSE
            IF ( NUMERO .EQ. ITYNUM ) THEN
               CALL TRNON3(NUMERO,IENUM,XG,YG,ZG,DX,DY,DZ,REMPLI)
            END IF
         END IF
      END IF
      END
