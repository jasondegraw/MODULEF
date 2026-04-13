      SUBROUTINE ZOOMPL(X1,Y1,IMANU)
C **********************************************************************
C      SEQUENCE DU ZOOM + DANS LES SOFT GRAPHIQUES
C
C     IMANU = 1 : ZOOM A LA SOURIS
C     IMANU = 0 : ZOOM MANUELLE ON ENTRE X Y
C **********************************************************************
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMVRA /XMIV(10,5),XMAV(10,5),YMIV(10,5),YMAV(10,5)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      INTEGER PILE
      CHARACTER*1 CAR
  100 FORMAT(' -- DEFINITION DU ZOOM MANUELLEMENT '/
     +       ' ENTREE XMIN YMIN - XMAX YMAX')
  101 FORMAT(' -- MANUAL ZOOM DEFINITION  '/
     +       ' PUT : XMIN YMIN - XMAX YMAX')
  102 FORMAT(' -- XMIN = ',E15.6,' YMIN = ',E15.6,' XMAX = ',E15.6,
     +           ' YMAX = ',E15.6)
      IMPRIM = IINFO('I')
      PILE(NUMBER) = PILE(NUMBER) + 1
      IF ( PILE(NUMBER) .EQ. 6 ) THEN
       PILE(NUMBER)     = 1
      END IF
      IEZOOM = 1
      IF (IMANU .EQ. 1) THEN
C       CALL GETXY(X1,Y1)
C       CALL GETXY(X2,Y2)
        CALL GETXYC(X2,Y2,CAR)
      ELSE
        CALL BIP(1)
        ILANG = IINFO('LANGUE')
        IF (ILANG .EQ. 0) THEN
           WRITE(IMPRIM,100)
        ELSE
           WRITE(IMPRIM,100)
        ENDIF
           CALL LIBRSP(X1)
           CALL LIBRSP(Y1)
           CALL LIBRSP(X2)
           CALL LIBRSP(Y2)
      ENDIF
      XMIZ(NUMBER) = MIN( X1,X2 )
      YMIZ(NUMBER) = MIN( Y1,Y2 )
      XMAZ(NUMBER) = MAX( X1,X2 )
      YMAZ(NUMBER) = MAX( Y1,Y2 )
      WRITE(IMPRIM,102) XMIZ(NUMBER),YMIZ(NUMBER),
     +                      XMAZ(NUMBER),YMAZ(NUMBER)
      KK = PILE(NUMBER)
      XMIV(NUMBER,KK)=XMIZ(NUMBER)
      XMAV(NUMBER,KK)=XMAZ(NUMBER)
      YMIV(NUMBER,KK)=YMIZ(NUMBER)
      YMAV(NUMBER,KK)=YMAZ(NUMBER)
      CALL CLEAN
      END
