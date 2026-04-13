      SUBROUTINE COUAFF(NOPTRA,NUMBER,NBRCOU)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :B.MULLER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 OUINON,IMPRES(11,2)*37
      CHARACTER*30 LEGX,LEGY,LEGCUR
      LOGICAL ITEST,ISORT,FCUR
      DIMENSION IADX(20),IADY(20),LEXY(20),NP1(20)
      DIMENSION NOPTRA(*)
C     ******  COMMONS PROPRES A TRAKOU   ******
      COMMON/ LEGEN2 /LEGX(10),LEGY(10),LEGCUR(20,10)
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
 6000 FORMAT(78('-'))
 6001 FORMAT(A)
 6005 FORMAT(A,I6)
 6006 FORMAT(A,A/1X,78('-'))
 6010 FORMAT(' -- TRACE : 0 ,  ETAT ACTUEL : VOIR , FINIR : FIN ',/
     +       ' --         OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- DRAW  : 0 , ACTUAL STATE : SEE ,    END : END ',/
     +       ' --         OR NUMBER OF THE ITEM TO MODIFY  ?')
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
       IMPRIM = IINFO('I')
       ILANG = IINFO('LANGUE')
 5000 CONTINUE
C        ---   ETAT ACTUEL   ---
       WRITE(IMPRIM,6000)
       IMPRES(11,1) = ' | 22 | ECHELLE EN X              | '
       IMPRES(11,2) = ' | 22 | X''S SCALE                 | '
       IMPRES(1,1)  = ' LINEAIRE                           '
       IMPRES(1,2)  = ' LINEAR                             '
       IMPRES(2,1)  = ' LOGARITHMIQUE (BASE 10)            '
       IMPRES(2,2)  = ' LOGARITHMIQUE ( 10''S BASIS )       '
       IMPRES(3,1)  = ' LINEAIRE                           '
       IMPRES(3,2)  = ' LINEAR                             '
       IMPRES(4,1)  = ' LOGARITHMIQUE (BASE 10)            '
       IMPRES(4,2)  = ' LOGARITHMIQUE ( 10''S BASIS )       '
       ITYPTR = NOPTRA(5) + 1
       IF ( IDEFGR .EQ. 0 ) THEN
          IF ( ITYPTR .EQ. 2 ) THEN
             ITRACX = -1
             NBINTX =  1
          ELSE IF ( ITYPTR .EQ. 3 ) THEN
             ITRACY = -1
             NBINTY =  1
          ELSE IF ( ITYPTR .EQ. 4 ) THEN
             ITRACX = -1
             ITRACY = -1
             NBINTX =  1
             NBINTY =  1
          END IF
       END IF
       WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITYPTR,ILANG+1)
       IMPRES(11,1) = ' | 22 | ECHELLE EN Y              | '
       IMPRES(11,2) = ' | 22 | Y''S SCALE                 | '
       IMPRES(2,1)  = ' LINEAIRE                           '
       IMPRES(2,2)  = ' LINEAR                             '
       IMPRES(3,1)  = ' LOGARITHMIQUE (BASE 10)            '
       IMPRES(3,2)  = ' LOGARITHMIQUE ( 10''S BASIS )       '
       WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITYPTR,ILANG+1)
       IMPRES(11,1) = ' | 61 | LEGENDE SUR LES AXES      | '
       IMPRES(11,2) = ' | 61 | AXIS WITH LEGEND          | '
       IMPRES(1,1) = 'NON                                 '
       IMPRES(1,2) = 'NO                                  '
       IMPRES(2,1) = 'OUI                                 '
       IMPRES(2,2) = 'YES                                 '
       IF ( LEGX(NUMBER) .EQ. ' '  .AND.  LEGY(NUMBER) .EQ. ' ' ) THEN
          NOPTRA(3) = 0
       END IF
       LEGAXE = NOPTRA(3)
       WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(LEGAXE+1,ILANG+1)
       IMPRES(11,1) = ' | 62 | DEFINITION DES AXES       | '
       IMPRES(11,2) = ' | 62 | AXIS''S DEFINITION         | '
       IMPRES(3,1) = ' AUTO                               '
       IMPRES(3,2) = ' AUTO                               '
       IMPRES(4,1) = ' MANUELLE                           '
       IMPRES(4,2) = ' PROVIDED BY THE USER               '
       WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IDEFGR+3,ILANG+1)
       IMPRES(11,1) = ' | 63 | COURBE(S) AVEC LEGENDE    | '
       IMPRES(11,2) = ' | 63 | CURVE(S) WITH LEGEND      | '
       IF (LEGCUR(NUMBER,1).EQ.' ' .AND. LEGCUR(NUMBER,1).EQ.' ') THEN
          NOPTRA(4) = 0
       END IF
       LEGCOU = NOPTRA(4)
       WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(LEGCOU+1,ILANG+1)
C     -------------------   MODIFICATIONS DE L'ETAT OU TRACE   ---------
 5004 CONTINUE
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,6011)
      ELSE
         WRITE (IMPRIM,6010)
      END IF
      CALL LIBMAJ(OUINON)
      IF ( OUINON(1:1) .EQ. '0' ) THEN
        RETURN
      ELSE IF  ( OUINON(1:1) .EQ. 'S' .OR. OUINON(1:1) .EQ. 'V' ) THEN
         GOTO 5000
      END IF
      IF ( OUINON(1:2) .EQ. '22' ) THEN
         IMPRES(11,1) = ' X Y LIN     : 0 , X LOG Y LIN : 1   '
         IMPRES(11,2) = ' X LIN Y LOG : 2 , X Y LOG     : 3 ? '
         WRITE (IMPRIM,6001) IMPRES(11,1)
         WRITE (IMPRIM,6001) IMPRES(11,2)
         CALL LIBENT( NOPTRA(5) )
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '61' ) THEN
        IF ( NOPTRA(3) .EQ. 0 ) THEN
            NOPTRA(3) = 1
            IMPRES(1,1) = ' LEGENDE POUR L''AXE DES X         ? '
            IMPRES(1,2) = ' LEGEND FOR THE X''AXIS            ? '
            IMPRES(2,1) = ' LEGENDE POUR L''AXE DES Y         ? '
            IMPRES(2,2) = ' LEGEND FOR THE Y''AXIS            ? '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            CALL LIBMAJ(LEGX(NUMBER))
            WRITE (IMPRIM,6001) IMPRES(2,ILANG+1)
            CALL LIBMAJ(LEGY(NUMBER))
         ELSE
            NOPTRA(3) = 0
         END IF
         GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '62' ) THEN
         CALL DEFGRX(NOPTRA(5),NOPTRA(3),LEGX(NUMBER),LEGY(NUMBER))
         NOP3 = NOPTRA(3)
         CALL DEFGRY(NOPTRA(5),NOPTRA(3),LEGX(NUMBER),LEGY(NUMBER))
         NOPTRA(3) = MAX( NOPTRA(3),NOP3 )
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '63' ) THEN
        IF ( NOPTRA(4) .EQ. 0 ) THEN
            NOPTRA(4) = 1
            DO 34 J=1,NBRCOU
               IMPRES(1,1) = ' LEGENDE POUR LA COURBE              '
               IMPRES(1,2) = ' LEGEND FOR THE CURVE NUMBER         '
               WRITE (IMPRIM,6005) IMPRES(1,ILANG+1),J
               CALL LIBMAJ(LEGCUR(NUMBER,J))
   34       CONTINUE
         ELSE
            NOPTRA(4) = 0
         END IF
         GO TO 5004
      ELSE
        GOTO 5004
      END IF
      END
