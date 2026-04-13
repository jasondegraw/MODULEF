      SUBROUTINE TRMCIE(IENUM,ITYNUM,NUMERO,XG,YG,DX,DY,NPO,NOPO,
     +           IAPO,MAI2,MAIK,NREF,COOR4,NNO,NONO,IANO,NCGE,NTYE,
     +                  ADRENO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER DES NUMEROS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IENUM : 0 RIEN , 1 ELEMENT , 2 POINT , 3 NOEUD , 4 SOUS DOMAINE
C          5 REF  , 6 REF POINT , 7 REF NOEUD , 8 REF ARETE
C  ITYNUM : 0 TOUT OU NUMERO A CONSIDERER
C  NTYE  : TYPE DE L'ELEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE B.MULLER INRIA 1986
C  ...................................................................
      INTEGER NOPO(*),IAPO(*),NREF(*),NONO(*),IANO(*),MAI2(*)
     +                 ,ADRENO(*)
      REAL COOR4(*),MAIK(*),XX(2),YY(2)
  100 FORMAT( ' %% ERREUR TRMCIE :TYPE ',I6,' INCONNU')
  200 FORMAT( ' %% ERREUR TRMCIE : LE NOMBRE DE POINTS = ',I6,/
     +        '                    LE NOMBRE DE NOEUDS = ',I6,/
     +        '                    LE NOMBRE DE SOMMETS= ',I6/
     +        '   LE CAS OU LE NOMBRE DE POINTS EST DIFFERENT',
     +        ' DU NOMBRE DE SOMMETS OU DU NOMBRE DE NOEUDS N''',
     +        'EST PAS TRAITE !')
      IF ( IENUM .EQ. 0 ) RETURN
      NDIM = MAI2(1)
      NCOPNP = MAI2(8)
C      N1   = NOP2(16)
C      ISET = NOP2(17)
C      ISEQ = NOP2(18)
      IF ( IENUM .EQ. 1 ) THEN
C        ---   NUMERO DES ELEMENTS   ---
         CALL TRNONU(NUMERO,IENUM,XG,YG,DX,DY)
         RETURN
      END IF
      IF ( IENUM .EQ. 2  .OR.  IENUM .EQ. 5  .OR.  IENUM .EQ. 6 ) THEN
C        ---   NUMEROS DES POINTS OU LEUR REFERENCE  ---
C     RECONNAISSANCE DU TYPE DE L'ELEMENT
         NBSOM = NBSOME(NCGE)
         IF (NBSOM .LT. NPO) THEN
            N1 = (NPO - NBSOM) / NBARET(NCGE)
            DX = DX /MAX(FLOAT(N1),1.)
            DY = DY /MAX(FLOAT(N1),1.)
         ENDIF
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
         IF (NPO .GT.NBSOME(NCGE) .AND. NPO .NE. NNO) THEN
           IMPRIM = IINFO('I')
           WRITE(IMPRIM,200)
           CALL ARRET(200)
         ENDIF
         DO 2 I=1,NNO
            NUM = NONO(I)
            IF ( IANO(NUM) .EQ. 1000000 ) THEN
               IANO(NUM) = NUM
               IF ( NCOPNP .EQ. 1 .OR. NPO .GT .NBSOME(NCGE)) THEN
C                 ---  NOEUDS = SOMMETS :
C        NBRE DE NOEUDS SUR LES ARETES , ET INTERNES , RESTE :
                  NBSOM = NBSOME(NCGE)
                 IF (NBSOM .LT. NPO) THEN
                   N1 = (NNO - NBSOM) / NBAREG(NCGE)
                   DX = DX /MAX(FLOAT(N1),1.)
                   DY = DY / MAX( FLOAT(N1),1. )
                 ENDIF
                  IF (NPO .GT. NBSOME(NCGE)) NUM = NOPO(I)
                  IX = NDIM * ( NUM - 1 ) + 1
                  IY = NDIM * ( NUM - 1 ) + 2
                  IF ( IENUM .EQ. 7 .OR.  IENUM .EQ. 5 ) THEN
                     NUMERO = NREF(I)
                     IF ( NUMERO .EQ. 0 ) GO TO 2
                     IF ( ITYNUM .NE. 0 ) THEN
                        IF ( NUMERO .NE. ITYNUM ) GO TO 2
                     END IF
                  ELSE
                     NUMERO = NONO(I)
                  END IF
                  IF(IENUM.EQ.5)THEN
                    CALL TRNONU(NUMERO,7,COOR4(IX),COOR4(IY),DX,DY)
                  ELSE
                    CALL TRNONU(NUMERO,IENUM,COOR4(IX),COOR4(IY),DX,DY)
                  ENDIF
               ELSE
C                 ---   NOEUDS <> SOMMETS
                  IF (NCGE .EQ. 4) THEN
C
C    FORMULE UTILISEE
C    VNOE = SOM1 +(SOM2-SOM1)*XREF+(SOM4-SOM1)*YREF +(SOM3-SOM2-SOM4+
C           SOM1)*XREF*YREF
                      IANOE = ADRENO(2*NTYE-1)
                      XREF = MAIK(IANOE + 2*(I-1))
                      YREF = MAIK(IANOE + 2*(I-1) + 1)
                      I1 = 2*NOPO(1)
                      I2 = 2*NOPO(2)
                      I3 = 2*NOPO(3)
                      I4 = 2*NOPO(4)
                  XXX = COOR4(I1-1) + (COOR4(I2-1) - COOR4(I1-1))
     +                *XREF+(COOR4(I4-1) - COOR4(I1-1))*YREF +
     +                 (COOR4(I3-1)-COOR4(I2-1)-COOR4(I4-1)+
     +                 COOR4(I1-1))*XREF*YREF
                  YYY = COOR4(I1) + (COOR4(I2) - COOR4(I1))
     +                *XREF+(COOR4(I4) - COOR4(I1))*YREF +
     +                 (COOR4(I3)-COOR4(I2)-COOR4(I4)+
     +                 COOR4(I1))*XREF*YREF
               ELSE IF (NCGE .EQ. 3) THEN
                      IANOE = ADRENO(NTYE)
                      XREF = MAIK(IANOE + 2*(I-1))
                      YREF = MAIK(IANOE + 2*(I-1) + 1)
                      I1 = 2*NOPO(1)
                      I2 = 2*NOPO(2)
                      I3 = 2*NOPO(3)
                   XXX = COOR4(I1-1) + (COOR4(I2-1) - COOR4(I1-1))
     +                *XREF+(COOR4(I3-1) - COOR4(I1-1))*YREF
                   YYY = COOR4(I1) + (COOR4(I2) - COOR4(I1))
     +                *XREF+(COOR4(I3) - COOR4(I1))*YREF
               ELSE IF (NCGE .EQ. 2) THEN
                 NUM = NOPO(I)
                 IX = NDIM * ( NUM - 1 ) + 1
                 IY = NDIM * ( NUM - 1 ) + 2
                 IF (I .LE. 2) THEN
                   XX(I)= COOR4(IX)
                   YY(I)= COOR4(IY)
                   XXX = XX(I)
                   YYY = YY(I)
                 ELSE
                  XXX = XX(1)+ (I-NPO)*(XX(2) - XX(1))/(NNO-NPO+1)
                  YYY = YY(1)+ (I-NPO)*(YY(2) - YY(1))/(NNO-NPO+1)
                 ENDIF
              ELSE
                 IMPRIM = IINFO('I')
                 WRITE(IMPRIM,100)
                 CALL ARRET(100)
              END IF
              IF ( IENUM .EQ. 5  .OR.  IENUM .EQ. 7 ) THEN
                  NUMERO = NREF(I)
                  IF ( NUMERO  .EQ. 0 ) GO TO 2
                   IF ( ITYNUM .NE. 0 ) THEN
                      IF ( NUMERO .NE. ITYNUM ) GO TO 2
                   END IF
                  ELSE
                     NUMERO = NONO(I)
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
