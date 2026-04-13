      SUBROUTINE DEFGRX(IOPT,LEGAXE,LEGX,LEGY)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CHARGER LE COMMON TRGRAX ( TRAKOU )
C  ---    IOPT = IOPTRA(5) DE TRAKOU 0 1(XLOG) 2(YLOG) 3(XYLOG)
C         LEGAXE : 0 PAS DE LEGENDE SUR LES AXES ( 1 SINON )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*37 IMPRES(11,2),OUINON*4
      CHARACTER*30 LEGX,LEGY
      LOGICAL ITEST,ISORT
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /       IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
C
 3000 FORMAT(A15,A4,A14,I6,A)
 1060 FORMAT('  -- ',A,' : '/A/A/A/A/A)
 1063 FORMAT('  -- ',A,' : '/A/A/A/A/A/A/A/A/A)
 1070 FORMAT(1X,A,' : '/A/A)
 1120 FORMAT(A/A/A/A/A/A)
 1130 FORMAT('  --  ',A,' :'/A/A)
 3140 FORMAT(A37,A)
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6002 FORMAT(A)
 6004 FORMAT(A,2(G15.7)/1X,78('-'))
 6005 FORMAT(A,I6)
 6006 FORMAT(A,A/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
 6008 FORMAT(A,3(G15.7)/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
 6010 FORMAT(' -- OK   0    OU  NUMERO DE L''ITEM A MODIFIER ?')
 6011 FORMAT(' -- OK   0    OR NUMBER OF THE ITEM TO MODIFY  ?')
C
      ILANG = IINFO('LANGUE')
      IMPRIM = IINFO('I')
C
 5000 WRITE (IMPRIM,6000)
C     ------   ETAT ACTUEL   ------
C     ------   AXE DES X     ------
         WRITE (IMPRIM,6000)
         IMPRES(11,1) = ' ---   DEFINITION POUR L''AXE DES X :'
         IMPRES(11,2) = ' ---   DEFINITION FOR THE X''S AXIS :'
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         WRITE (IMPRIM,6000)
         IF ( IOPT .EQ. 0 ) ITYP = 2
         IF ( IOPT .EQ. 1 ) ITYP = 3
         IF ( IOPT .EQ. 2 ) ITYP = 2
         IF ( IOPT .EQ. 3 ) ITYP = 3
         IMPRES(1,1) = ' | 10 | ECHELLE                   | '
         IMPRES(1,2) = ' | 10 | SCALE                     | '
         IMPRES(2,1) = ' LINEAIRE '
         IMPRES(2,2) = ' LINEAR   '
         IMPRES(3,1) = ' LOGARITMIQUE '
         IMPRES(3,2) = ' LOGARITMIQUE '
         WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(ITYP,ILANG+1)
         ITYPG = ITYP
         IMPRES(1,1) = ' | 11 | LEGENDE SUR LES AXES      | '
         IMPRES(1,2) = ' | 11 | LEGEND ON THE 2 AXIS      | '
         IMPRES(11,1) = 'OUI'
         IMPRES(11,2) = 'YES'
         IMPRES(10,1) = 'NON'
         IMPRES(10,2) = 'NO '
         ITYP = 10 + LEGAXE
         WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(ITYP,ILANG+1)
         IF ( ITYPG .EQ. 3 ) GO TO 5001
         IMPRES(1,1) = ' | 12 | DEFINITION GRADUATIONS    | '
         IMPRES(1,2) = ' | 12 | DEFINITION GRADUATIONS    | '
         IMPRES(9,1) = ' DECOUPE AUTOMATIQUE '
         IMPRES(9,2) = ' AUTOMATIC CUT '
         IMPRES(10,1) = ' DECOUPE EN INTERVALLES DEFINIS'
         IMPRES(10,2) = ' CUT IN GIVEN INTERVALS '
         IF ( IMODX .EQ. 0 ) THEN
             ITYP = 9
         ELSE
             ITYP = 10
         END IF
         WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(ITYP,ILANG+1)
         IF ( IMODX .EQ. 0 ) THEN
            IMPRES(1,1) = ' | 13 | NOMBRE D''INTERVALLES      | '
            IMPRES(1,2) = ' | 13 | NUMBER OF INTERVALS       | '
            WRITE ( IMPRES(11,1) , '(I6)' ) NBINTX
            WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(11,1)
            IMPRES(1,1) = ' | 14 | NOMBRE DE SOUS-INTERVALLES| '
            IMPRES(1,2) = ' | 14 | NUMBER OF SUB-INTERVALS   | '
            WRITE ( IMPRES(11,1) , '(I6)' ) NBSUBX
            WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(11,1)
         ELSE
            IMPRES(1,1) = ' | 15 | TAILLE DES INTERVALLES    | '
            IMPRES(1,2) = ' | 15 | SIZE OF INTERVALS         | '
            WRITE ( IMPRES(11,1) , '(G10.5)' ) XLONG
            WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(11,1)
         END IF
         IMPRES(1,1) = ' | 16 | FORMAT DES VALEURS        | '
         IMPRES(1,2) = ' | 16 | VALUES''S FORMAT           | '
         IF ( IFORMX .GT. 0 ) THEN
            WRITE ( IMPRES(11,1) , '(A3,I6)' ) 'F*.',IFORMX
         ELSE IF ( IFORMX .EQ. -1 ) THEN
            WRITE ( IMPRES(11,1) , '(A3)' ) 'I* '
         ELSE IF ( IFORMX .LT. -1 ) THEN
            WRITE ( IMPRES(11,1) , '(A3,I6)' ) 'E*.',IFORMX
         END IF
         WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(11,1)
 5001    CONTINUE
         IMPRES(1,1) = ' | 17 | FACTEUR DE TAILLE  (X)    | '
         IMPRES(1,2) = ' | 17 | SIZE''S FACTOR      (X)    | '
         WRITE (IMPRIM,6007) IMPRES(1,ILANG+1),TAIXX
         IMPRES(1,1) = ' | 18 | FACTEUR DE TAILLE  (Y)    | '
         IMPRES(1,2) = ' | 18 | SIZE''S FACTOR      (Y)    | '
         WRITE (IMPRIM,6007) IMPRES(1,ILANG+1),TAIXY
         IMPRES(1,1) = ' | 20 | RETOUR AU MODE AUTOMATIQUE| '
         IMPRES(1,2) = ' | 20 | RETURN TO AUTOMATIC TYPES | '
         IMPRES(10,1) = 'NON'
         IMPRES(10,2) = 'NO '
         WRITE (IMPRIM,6006) IMPRES(1,ILANG+1),IMPRES(10,ILANG+1)
C     -------------------   MODIFICATIONS DE L'ETAT OU OK   ---------
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,6011)
      ELSE
         WRITE (IMPRIM,6010)
      END IF
      CALL LIBMAJ(OUINON)
      IF ( OUINON(1:1) .EQ. '0' ) THEN
         RETURN
      ELSE IF ( OUINON(1:2) .EQ. '20' ) THEN
C        ------   DEFINITION AUTOMATIQUE PROPOSEE   ------
         IDEFGR = 0
         CALL DEFGRA
         IF ( IOPT .EQ. 1 ) THEN
            ITRACX = -1
            NBINTX =  1
         ELSE IF ( IOPT .EQ. 2 ) THEN
            ITRACY = -1
            NBINTY =  1
         ELSE IF ( IOPT .EQ. 3 ) THEN
            ITRACX = -1
            ITRACY = -1
            NBINTX =  1
            NBINTY =  1
         END IF
      ELSE IF ( OUINON(1:2) .EQ. '10' ) THEN
         IDEFGR = 1
         IMPRES(11,1) = ' X Y LIN     : 0 , X LOG Y LIN : 1   '
         IMPRES(11,2) = ' X LIN Y LOG : 2 , X Y LOG     : 3 ? '
         WRITE (IMPRIM,6001) IMPRES(11,1)
         WRITE (IMPRIM,6001) IMPRES(11,2)
         CALL LIBENT( IOPT )
         IF ( IOPT .EQ. 1 ) THEN
            ITRACX = -1
            NBINTX =  1
         ELSE IF ( IOPT .EQ. 2 ) THEN
            ITRACY = -1
            NBINTY =  1
         ELSE IF ( IOPT .EQ. 3 ) THEN
            ITRACX = -1
            ITRACY = -1
            NBINTX =  1
            NBINTY =  1
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '11' ) THEN
         IDEFGR = 1
         IF ( LEGAXE .EQ. 0 ) THEN
            LEGAXE = 1
            IMPRES(1,1) = ' LEGENDE POUR L''AXE DES X         ? '
            IMPRES(1,2) = ' LEGEND FOR THE X''AXIS            ? '
            IMPRES(2,1) = ' LEGENDE POUR L''AXE DES Y         ? '
            IMPRES(2,2) = ' LEGEND FOR THE Y''AXIS            ? '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            CALL LIBMAJ(LEGX)
            WRITE (IMPRIM,6001) IMPRES(2,ILANG+1)
            CALL LIBMAJ(LEGY)
         ELSE
            LEGAXE = 0
         END IF
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '12' ) THEN
         IDEFGR = 1
         IMPRES(1,1) = ' DIVISION EN N INTERVALLES      0    '
         IMPRES(1,2) = ' CUT WITH N INTERVALS           0    '
         IMPRES(2,1) = ' ON DONNE LA TAILLE DE CEUX-CI  1  ? '
         IMPRES(2,2) = ' SIZE OF THESE IS GIVEN         1  ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         WRITE (IMPRIM,6001) IMPRES(2,ILANG+1)
         CALL LIBENT(IMODX)
         IF ( IMODX .EQ. 0 ) THEN
            GO TO 5000
         ELSE
            IMPRES(1,1) = ' TAILLE EN %  0 , EN UNITES COURBE 1'
            IMPRES(1,2) = ' SIZE IN %  0 , IN CURVE''S UNITY 1  '
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            CALL LIBENT(ITAIL)
            NBINTX = 1
            IF ( ITAIL .EQ. 1 ) THEN
               IMODX = 2
               IMPRES(1,1) = ' TAILLE ? '
               IMPRES(1,2) = ' SIZE   ? '
            ELSE
               IMPRES(1,1) = ' POURCENTAGE ( ENTRE 0. ET 1. ) ? '
               IMPRES(1,2) = ' PERCENTAGE ( FROM 0. TO 1. )   ? '
            END IF
            WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
            CALL LIBRSP(XLONG)
            GO TO 5000
         END IF
      ELSE IF ( OUINON(1:2) .EQ. '13' ) THEN
         IDEFGR = 1
         IMPRES(1,1) = ' NOMBRE D''INTERVALLES              ? '
         IMPRES(1,2) = ' NUMBER OF INTERVALS               ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBENT(NBINTX)
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '14' ) THEN
         IDEFGR = 1
         IMPRES(1,1) = ' NOMBRE DE SOUS-INTERVALLES        ? '
         IMPRES(1,2) = ' NUMBER OF SUB-INTERVALS           ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBENT(NBSUBX)
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '15' ) THEN
         IDEFGR = 1
         IMPRES(1,1) = ' TAILLE ? '
         IMPRES(1,2) = ' SIZE   ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBRSP(XLONG)
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '16' ) THEN
         IDEFGR = 1
         IMPRES(1,1) = ' FORMAT -1 : I*, -N : E.N, N : F.N ?'
         WRITE (IMPRIM,6001) IMPRES(1,1)
         CALL LIBENT(IFORMX)
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '17' ) THEN
         IDEFGR = 1
         IMPRES(1,1) = ' FACTEUR SELON X ? '
         IMPRES(1,2) = ' FACTOR FOR X    ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBRSP(TAIXX)
         GO TO 5000
      ELSE IF ( OUINON(1:2) .EQ. '18' ) THEN
         IDEFGR = 1
         IMPRES(1,1) = ' FACTEUR SELON Y ? '
         IMPRES(1,2) = ' FACTOR FOR Y    ? '
         WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
         CALL LIBRSP(TAIXY)
         GO TO 5000
      ELSE
         GO TO 5000
      END IF
      END
