      SUBROUTINE TRCOLE(IOPTRA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES LEGENDE LORS DE LA VISUALISATION D'UNE COUPE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      PARAMETER (NCOUP = 7)
      DIMENSION DIRECR(3),POSIT(3),XX(3),YY(3),DECAL(9)
      CHARACTER*30 LEGX,LEGY,LEGCUR
      CHARACTER*40 TEXTE(20),NMECOU(NCOUP)*3
      CHARACTER*72 NOMNOP,NOMB,NOMCOO,MNEMON*4
      INTEGER IOPTRA(8)
      COMMON/ TRAVA1 /NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     COMMONS POUR LE TRACE :
      COMMON/ COMTRO /NUMBER,JFIL(11),XFIL(60)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ CTRQSD /NOMNOP(10),NOMB(10),NOMCOO(10)
      COMMON/ COUPES /IDFCOU,NBCOUP,NTYCOU(NCOUP),COUMIN(NCOUP),
     +        COUMAX(NCOUP),NDLCOU(NCOUP),COUPMI(NCOUP),COUPMA(NCOUP)
      COMMON/ LEGEN2 /LEGX(10),LEGY(10),LEGCUR(20,10)
      LOGICAL FCUR
      INTEGER COULRF
      EXTERNAL COULRF
      DATA NMECOU /'VC ','DX ','DY ','GR ','ADX','ADY','AGR'/
C     ------------------------------------------------------------------
C     INQUIRE SI ENTREES POSSIBLES
      NDI23 = 2
      CALL INQCUR(FCUR)
      ILANG = IINFO('LANGUE')
      CALL THICK(0.01)
C
C        COULEUR DU TEXTE ET DES LIMITS
      CALL LIGH3(-1,-1,COULRF(-2))
      IF ( IELEG .EQ. 1 ) THEN
C        ---   LEGENDE GENERALE ( TITRE, ... )   ---
         IFEN = 2
         DIFFX = XMAF(IFEN) - XMIF(IFEN)
         DIFFY = YMAF(IFEN) - YMIF(IFEN)
         CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
         CALL MASQU2(0.,DIFFX,0.,DIFFY)
         CALL THICK(0.5)
         CALL LIMITS(0)
         CALL THICK(0.01)
         CALL DRAW3(0)
         SAUTX  = DIFFX / 27.
         SAUTY  = DIFFY / 80.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(3)  = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = DIFFY - 3. * SAUTY
         CALL THICK(0.5)
         WRITE (TEXTE(1),'(A10)') 'MODULEF : '
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         CALL THICK(0.01)
         WRITE (TEXTE(1),'(4A4)') (NOMCRE(K),K=1,4)
         POSIT(1) = 10. * SAUTX + POSIT(1)
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         POSIT(1) = 2. * SAUTX
         POSIT(2) = POSIT(2) - 2. * SAUTY
         SAUTX = DIFFX / 40.
         SAUTY = DIFFY / 80.
         DIRECR(1) = SAUTX
         POSIT(1) = 2. * SAUTX
         WRITE (TEXTE(1),'(A30)') LEGCUR(1,1)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(2A4)') (NDATE(K),K=1,2)
         CALL TRNOCA(TEXTE(1),8,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMNOP(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 3. * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMCOO(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         IF ( NOMB(NUMBER) .NE. ' ' ) THEN
            POSIT(2) = POSIT(2) - 3. * SAUTY
            WRITE (TEXTE(1),'(A40)') NOMB(NUMBER)(1:40)
            CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         END IF
         XX(1) = 0.
         XX(2) = DIFFX
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         SAUTY  = DIFFY / 40.
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A21,I6)') ' NOMBRE DE COUPES  : ',NBCOUP
         WRITE (TEXTE(2),'(A21,I6)') ' NUMBER OF CUT     : ',NBCOUP
         CALL TRNOCA(TEXTE(ILANG+1),27,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A26)') 'EXTREMA DE LA FONCTION  : '
         WRITE (TEXTE(2),'(A26)') 'EXTREMA OF THE FUNCTION :  '
         CALL TRNOCA(TEXTE(ILANG+1),26,POSIT,DIRECR,DIRECR)
         WRITE (TEXTE(1),'(A36)') 'NUMERO : MAXIMUM     : MINIMUM   '
         WRITE (TEXTE(2),'(A36)') 'NUMER0 : MAXIMUM     : MINIMUM   '
         POSIT(1) =  SAUTX
         POSIT(2) = POSIT(2) - 2. * SAUTY
         CALL TRNOCA(TEXTE(ILANG+1),36,POSIT,DIRECR,DIRECR)
         DO 100 J = 1 , NBCOUP
           POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(I6,A4,G12.5,A4,G12.5)') J,'  | ',COUMAX(J),
     +   '  | ',COUMIN(J)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
  100    CONTINUE
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A26)') 'EXTREMA DE LA COUPE     : '
         WRITE (TEXTE(2),'(A26)') 'EXTREMA OF THE CUT      :  '
         CALL TRNOCA(TEXTE(ILANG+1),26,POSIT,DIRECR,DIRECR)
         WRITE (TEXTE(1),'(A36)') 'NUMERO : MAXIMUM     : MINIMUM   '
         WRITE (TEXTE(2),'(A36)') 'NUMBER : MAXIMUM     : MINIMUM   '
         POSIT(2) = POSIT(2) - 2. * SAUTY
         CALL TRNOCA(TEXTE(1),36,POSIT,DIRECR,DIRECR)
         DO 101 J = 1 , NBCOUP
           POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(I6,A4,G12.5,A4,G12.5)') J,'  | ',COUPMA(J),
     +   '  | ',COUPMI(J)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
  101    CONTINUE
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         EPAIS = 0.05 * FLOAT( IOPTRA(2) )
         DO 4 J=1,NBCOUP
           POSIT(2) = POSIT(2) - 1.5 * SAUTY
           XX(1) = DIFFX / 12.
           XX(2) = XX(1) + DIFFX / 22.
           XX(3) = XX(2) + DIFFX / 22.
           YY(1) = POSIT(2)
           YY(2) = POSIT(2)
           YY(3) = POSIT(2)
           CALL THICK(EPAIS)
           ITRAIT = J-1
           CALL DRAW3(ITRAIT)
           CALL POLY2(XX,YY,2)
           POSIT1 = POSIT(1)
           POSIT(1) = POSIT(1) + XX(2) + XX(1)
           K  = NTYCOU(J)
           WRITE ( TEXTE, '(A3,A3)' ) ' : ',NMECOU(K)
           CALL DRAW3(0)
           CALL THICK(0.01)
           CALL TRNOCA(TEXTE,40,POSIT,DIRECR,DIRECR)
           POSIT(1) = POSIT(1) + XX(3)
           NDT2 = NDLCOU(J) -(NDLCOU(J)/100)*100
           INTER = MNEMO(NDT2,MNEMON,0)
           WRITE ( TEXTE, '(A7,I3,A9,A4)' ) ' INC : ',NDLCOU(J)/100,
     +     ' MNEMO : ',MNEMON
           CALL DRAW3(0)
           CALL THICK(0.01)
           CALL TRNOCA(TEXTE,40,POSIT,DIRECR,DIRECR)
           POSIT(1) = POSIT1
    4       CONTINUE
C        ---   INDICATIONS   ---
         IFEN = 4
         DIFFX = XMAF(IFEN) - XMIF(IFEN)
         DIFFY = YMAF(IFEN) - YMIF(IFEN)
         CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
         CALL MASQU2(0.,DIFFX,0.,DIFFY)
         CALL THICK(0.5)
         CALL LIMITS(0)
         CALL THICK(0.01)
         SAUTX = DIFFX / 40.
         SAUTY = DIFFY / 3.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = SAUTY
         POSIT(3) = 0.
         TEXTE(1) = ' TRACE DE COUPES   '
         TEXTE(2) = ' CUT''S DRAWN    '
         CALL TRNOCA(TEXTE(ILANG+1),20,POSIT,DIRECR,DIRECR)
      ENDIF
C        ---   MENU   ---
C           ENTREES POSSIBLES SUR LE DEVICE
            IFEN = 6
            IF ( IELEG .EQ. 1 ) IFEN = 3 
            DIFFX = XMAF(IFEN) - XMIF(IFEN)
            DIFFY = YMAF(IFEN) - YMIF(IFEN)
            CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
            CALL MASQU2(0.,DIFFX,0.,DIFFY)
            CALL THICK(0.5) 
C 
            IF ( IELEG .EQ. 1 ) THEN
               CALL LIMITS(0)  
            END IF
            IF ( IELEG .EQ. 0 .AND. FCUR ) THEN
               CALL LIMITS(0)  
            END IF 
C
            CALL THICK(0.01)
        IF ( FCUR ) THEN
            IF ( IELEG .EQ. 1 ) THEN
               SAUTX = DIFFX / 50.
               SAUTY = DIFFY / 15.
               DIRECR(1) = SAUTX
               DIRECR(2) = 0.
               DIRECR(3) = 0.
               POSIT(1) = 2. * SAUTX
               POSIT(2) = DIFFY - 3*SAUTY
               POSIT(3) = 0.
               IF ( ILANG.EQ.1 ) THEN
                  TEXTE(1) = ' END OF THE CUT: 0 '
                  TEXTE(2) = ' CONTINUE      : 1 '
                  TEXTE(3) = ' REFRESH       : 4 '
                  TEXTE(4) = ' END           : 5 '
                  TEXTE(5) = ' SOFTCOPY      : 8 '
                  TEXTE(6) = ' HARDCOPY      : 9 '
               ELSE
                  TEXTE(1) = ' FIN DES COUPES: 0 '
                  TEXTE(2) = ' CONTINUER     : 1 '
                  TEXTE(3) = ' RAFRAICHIR    : 4 '
                  TEXTE(4) = ' FIN           : 5'
                  TEXTE(5) = ' SOFTCOPIE     : 8 '
                  TEXTE(6) = ' HARDCOPIE     : 9 '
               END IF
               DO 1 J=1,6
                  CALL TRNOCA(TEXTE(J),19,POSIT,DIRECR,DIRECR)
                  POSIT(2) = POSIT(2) - 2. * SAUTY
    1          CONTINUE
            ELSE
               SAUTX = DIFFX / 175.
               SAUTY = DIFFY / 3.
               DIRECR(1) = SAUTX
               DIRECR(2) = 0.
               DIRECR(3) = 0.
               POSIT(1) = SAUTX
               POSIT(2) = SAUTY
               POSIT(3) = 0.
               DO 2 J=1,9
                  DECAL(J) = 20.
    2          CONTINUE
               TEXTE(2) = ' CONTINUE : 1 '
               IF ( ILANG.EQ.1 ) THEN
                  TEXTE(1) = ' CUT END : 0 '
                  TEXTE(3) = ' REFRESH  : 4 '
                  TEXTE(4) = ' STOP : 5'
                  TEXTE(5) = ' SOFTCOPY : 8'
                  TEXTE(6) = ' HARDCOPY : 9'
               ELSE
                  TEXTE(1) = ' FIN COUPES : 0 '
                  TEXTE(3) = ' RAFRAICHIR : 4'
                  TEXTE(4) = ' STOP : 5'
                  TEXTE(5) = ' SOFTCOPIE : 8'
                  TEXTE(6) = ' HARDCOPIE : 9'
               END IF
               DO 3 J=1,6
                  CALL TRNOCA(TEXTE(J),15,POSIT,DIRECR,DIRECR)
                  POSIT(1) = POSIT(1) + DECAL(J) * SAUTX
    3          CONTINUE
            END IF
         ELSE
C           PAS D'ENTREES POSSIBLES SUR LE DEVICE
            RETURN
         END IF
      END
