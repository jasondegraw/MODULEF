      SUBROUTINE TRACLE(IOPTRA,ILEG,NBRCOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES LEGENDE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      DIMENSION DIRECR(3),POSIT(3),XX(2),YY(2),DECAL(9)
      CHARACTER*30 TEXTE(20)*40,LEGX,LEGY,LEGCUR
      CHARACTER*72 NOMNOP,NOMB,NOMCOO
      INTEGER PILE,IOPTRA(8),TAIL
      COMMON/ TRAVA1 /NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     COMMONS POUR LE TRACE :
      COMMON/ LEGEN2 /LEGX(10),LEGY(10),LEGCUR(20,10)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ CTRQSD /NOMNOP(10),NOMB(10),NOMCOO(10)
      COMMON /TRCARA /ICOUL(20),ITRAIT(20),ITYPE(20),ISYMB(20),
     +                ITAIL(20),IEPAI(20)
      LOGICAL FCUR
      INTEGER COULRF
      EXTERNAL COULRF
C     ------------------------------------------------------------------
C     INQUIRE SI ENTREES POSSIBLES
      CALL INQCUR(FCUR)
      ILANG = IINFO('LANGUE')
      CALL THICK(0.01)
      NDI23 = 2
C
C        COULEUR DU TEXTE ET DES LIMITS
      CALL LIGH3(-1,-1,COULRF(-2))
      IF ( ILEG .EQ. 1 ) THEN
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
         SAUTY  = DIFFY / 40.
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
         SAUTX = DIFFX / 30.
         SAUTY = DIFFY / 40.
         DIRECR(1) = SAUTX
         POSIT(1) = 2. * SAUTX
         WRITE (TEXTE(1),'(10A4)') (NTITRE(K),K=1,10)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(2A4)') (NDATE(K),K=1,2)
         CALL TRNOCA(TEXTE(1),8,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMNOP(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         XX(1) = 0.
         XX(2) = DIFFX
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A21,I6)') ' NOMBRE DE COURBES : ',NBRCOU
         WRITE (TEXTE(2),'(A21,I6)') ' NUMBER OF CURVES  : ',NBRCOU
         CALL TRNOCA(TEXTE(ILANG+1),27,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A24)') 'EXTREMA EN X       :    '
         WRITE (TEXTE(2),'(A24)') 'EXTREMA ( X''S AXIS )  : '
         WRITE (TEXTE(3),'(A24)') 'EXTREMA EN Y       :    '
         WRITE (TEXTE(4),'(A24)') 'EXTREMA ( Y''S AXIS )  : '
         CALL TRNOCA(TEXTE(ILANG+1),24,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
C         IMA = PILE(NUMBER)      OPTIM
         XMIN = XMIO(NUMBER)
         XMAX = XMAO(NUMBER)
         WRITE (TEXTE(1),'(G10.2,G10.2)') XMIN,XMAX
         CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         CALL TRNOCA(TEXTE(ILANG+3),24,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         YMIN = YMIO(NUMBER)
         YMAX = YMAO(NUMBER)
         WRITE (TEXTE(1),'(G10.2,G10.2)') YMIN,YMAX
         CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         IF ( IOPTRA(4) .EQ. 1 ) THEN
            CALL INBCOL(NBCOL)
            EPAIS = 0.25 * FLOAT( IOPTRA(2) )
            DO 4 J=1,NBRCOU
               POSIT(2) = POSIT(2) - 1.5 * SAUTY
               XX(1) = DIFFX / 12.
               XX(2) = XX(1) + DIFFX / 8.
               YY(1) = POSIT(2)
               YY(2) = POSIT(2)
               CALL THICK(EPAIS)
               IF ( ITYPE(J) .NE. 1 ) THEN
                  CALL DRAW3(ITRAIT( J ))                         
                  CALL LIGH3(0,0,COULRF(ICOUL( J )))
                  EPAIS = 0.25 * FLOAT( IEPAI(J) )                 
                  CALL THICK(EPAIS)                                 
                  CALL POLY2(XX,YY,2)                               
               END IF
               IF ( ABS(ITYPE(J)) .EQ. 1 ) THEN
                  CALL DRAW3(ITRAIT(J))
                  CALL LIGH3(-1,-1,COULRF(ICOUL(J)))
                  EPAIS = 0.25 * FLOAT( IEPAI(J) )                
                  CALL THICK(EPAIS) 
                  TAIL = ITAIL(J)                               
                  IF( TAIL .EQ. 1 ) THEN 
                    TAILLE = 0.333
                  ELSE IF ( TAIL .EQ. 2 ) THEN 
                    TAILLE = 0.667
                  ELSE IF ( TAIL .EQ. 3 ) THEN 
                    TAILLE = 1.00
                  ELSE
                    TAILLE = 0.165 
                  ENDIF 
                  CALL DRW3TX(TAILLE,0.,0)                        
                  CALL SYMB2(XX,YY,2,ISYMB(J),LUXE,1)
                  DECAL(1) = ( XX(1) + XX(2) ) / 2.
                  YY(1) = ( YY(1) + YY(2) ) / 2.
                  CALL SYMB2(DECAL,YY,1,ISYMB(J),LUXE,1)
                  CALL DRAW3(0)
               END IF
               CALL DRW3TX(0.33,0.,0)                                
               POSIT1 = POSIT(1)
               POSIT(1) = POSIT(1) + XX(2) + XX(1)
               WRITE ( TEXTE, '(A3,A30)' ) ' : ',LEGCUR(NUMBER,J)
               CALL DRAW3(0)
               CALL LIGH3(-1,-1,COULRF(-2))                           
               CALL THICK(0.01)
               CALL TRNOCA(TEXTE,40,POSIT,DIRECR,DIRECR)
               POSIT(1) = POSIT1
    4       CONTINUE
         END IF
      ELSE IF ( ILEG .EQ. 2 ) THEN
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
         TEXTE(1) = ' TRACE DE COURBES   '
         TEXTE(2) = ' CURVES''S DRAWN    '
         CALL TRNOCA(TEXTE(ILANG+1),20,POSIT,DIRECR,DIRECR)
      ELSE IF ( ILEG .EQ. 3 ) THEN
C        ---   MENU   ---
         IFEN = 6
         IF ( IELEG .EQ. 1 ) IFEN = 3
         CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),
     +                  YMAF(IFEN),'COURBES   ')
      END IF
      END
