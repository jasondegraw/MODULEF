      SUBROUTINE REFE03(NR,*)
C ======================================================================
C BUT : MENU 'ITEMS TRACES'
C ======================================================================
C ENTREE : RIEN
C SORTIE :
C     NR = NOMBRE DE RETURN 1 RESTANT
C     * : RETURN DE REMONTE DE L'ARBRE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA MAI 1988
C ======================================================================
C
      COMMON M(1)
      CHARACTER*20 ITEM,CODE,TYPTR(9),CAR*1
      LOGICAL ETAT
C
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
C
      DATA TYPTR / 'ARE                 ' , 'VIS                 ',
     +             'NVIS                ' , 'SHRT                ',
     +             'SHR                 ' , 'NSHR                ',
     +             'TAR                 ' , 'TSHR                ',
     +             'NUAG                '/
C
      IOPTIN = IOPTRA(1)
      CALL ADDARB(1,'ITEMS TRACES...')
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL DACTIV('G',1)
      CALL AFFMEN('ITEMS TRACES')
      CALL AFFMEN('MENU VALIDER')
C
      ISIGN = ISIGNE( IOPTRA(1) )
C
      IF ( SUSGRA ) CALL ALLCOD(1,'SUS')
      IF ( MIXT ) CALL ALLCOD(1,'ORI')
      IF ( ISIGN .LT. 0 ) CALL ALLCOD(1,'COP')
C
      IF ( REMPLI ) CALL ALLCOD(1,'REMP')
C
      CALL ALLICD(1,ABS(IOPTRA(1)))
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
C
C
      IF ( CODE .EQ. 'Q' ) THEN
C         IF ( IOPTIN .NE. IOPTRA(1) ) CALL MESAG0('DESSIN DE REFEXX',
C     +                                          'RAFRAICHIS TOI' ,M)
         IF ( IOPTIN .NE. IOPTRA(1) )
     +      CALL REFECO('> OPTION DE TRACE MODIFIEE')
         NR = 0
         CALL SUBARB(1)
         CALL ITEINI(1)
         RETURN 1
C
      ELSE IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
C         IF ( IOPTIN .NE. IOPTRA(1) ) CALL MESAG0('DESSIN DE REFEXX',
C     +                                          'RAFRAICHIS TOI' ,M)
         IF ( IOPTIN .NE. IOPTRA(1) )
     +      CALL REFECO('> OPTION DE TRACE MODIFIEE')
         NR = ITEARB - 2
         CALL SUBARB(1)
         CALL ITEINI(1)
         RETURN 1
C
      ELSE IF ( CODE .EQ. 'ARE' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 1 * ISIGN
C
      ELSE IF ( CODE .EQ. 'VIS' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 2 * ISIGN
C
      ELSE IF ( CODE .EQ. 'NVIS' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 3 * ISIGN
C
      ELSE IF ( CODE .EQ. 'SHRT' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 4 * ISIGN
C
      ELSE IF ( CODE .EQ. 'SHR' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 5 * ISIGN
C
      ELSE IF ( CODE .EQ. 'NSHR' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 6 * ISIGN
C
      ELSE IF ( CODE .EQ. 'TAR') THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 7 * ISIGN
C
      ELSE IF ( CODE .EQ. 'TSHR' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 8 * ISIGN
C
      ELSE IF ( CODE  .EQ. 'NUAG' ) THEN
         CALL ETEICD(1,ABS(IOPTRA(1)))
         IOPTRA(1) = 9 * ISIGN
C
      ELSE IF ( CODE .EQ. 'SUS' ) THEN
         CALL INVCOD(1,'SUS',SUSGRA)
C
      ELSE IF ( CODE .EQ. 'COP' ) THEN
         CALL INVCOD(1,'COP',ETAT)
         IOPTRA(1) = ABS(IOPTRA(1))
         IF ( ETAT ) IOPTRA(1) = -IOPTRA(1)
         ISIGN = - ISIGN
C
      ELSE IF ( CODE .EQ. 'REMP' ) THEN
         CALL INVCOD(1,'REMP',REMPLI)
C
      ELSE IF ( CODE .EQ. 'ORI' ) THEN
         CALL INVCOD(1,CODE,MIXT)
C
      ELSE IF ( CODE .EQ. 'X' ) THEN
         CALL MESAG0('DESSIN DE REFEXX', 'RAFRAICHIS TOI' ,M)
         IOPTIN = IOPTRA(1)
C
C
      ELSE
         CALL REFECO('> REFE09: NON APPELABLE D''ICI')
      ENDIF
C
      CALL ALLICD(1,ABS(IOPTRA(1)))
      GOTO  1
      END
