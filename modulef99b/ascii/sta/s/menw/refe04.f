      SUBROUTINE REFE04(NR,*)
C ======================================================================
C BUT : INTERACTIF DE REFEXX  : 'TOURNER AUTOUR'
C     MAUVAISE PROGRAMMATION UTILISANT LES MENUS (INQITE)  !!!!!!!!
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA MAI 1988
C ======================================================================
C
C
      COMMON M(1)
      CHARACTER*20 ITEM,CODE,CAR*1,BUFFER*80
      LOGICAL ETAT,INQITE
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
  30  FORMAT('> HORIZONTAL:',F6.2,'  VERTICAL:',F6.2)
C
C
      CALL ITEINI(1)
      CALL DACTIV('G',1)
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
C
      CALL ADDARB(1,'TOURNER AUTOUR...')
      CALL AFFMEN('TOURNER AUTOUR')
      CALL AFFMEN('PAR DEFAUT ANGLES')
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
C
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         IF ( INQITE(1,3) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LA DROITE',M)
         IF ( INQITE(1,4) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LA GAUCHE',M)
         IF ( INQITE(1,6) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LE HAUT',M)
         IF ( INQITE(1,7) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LE BAS',M)
         CALL SUBARB(1)
         NR = ITEARB - 2
         RETURN 1
C
C
      ELSE IF ( CODE .EQ.  'AH' ) THEN
         CALL ALLCOD(2,CODE)
         CALL EFFFEG(2)
         CALL INPRSP(2,'>> VALEUR DE L''ANGLE EN DEGRE : ',ANGLEH)
         CALL EFFFEG(2)
         CALL ETECOD(2,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'AV') THEN
         CALL ALLCOD(2,CODE )
         CALL EFFFEG(2)
         CALL INPRSP(2,'>> VALEUR DE L''ANGLE EN DEGRE : ',ANGLEV)
         CALL EFFFEG(2)
         CALL ETECOD(2,CODE )
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'RAP' ) THEN
         BUFFER = ' '
         WRITE(BUFFER,30)ANGLEH,ANGLEV
         CALL REFECO( BUFFER )
         GOTO 1
C
C
      ELSE IF ( NUFEN.EQ.1) THEN
         IF ( NUITEM.EQ.1 .OR. NUITEM.EQ.2 ) THEN
            CALL INVCOD(1,CODE,ETAT)
            IF ( NUITEM .EQ. 1 ) THEN
               CALL ETECOD(1,'G')
            ELSE
               CALL ETECOD(1,'D')
            ENDIF
C
         ELSE IF ( NUITEM.EQ.3 .OR. NUITEM.EQ.4 ) THEN
            CALL INVCOD(1,CODE,ETAT)
            IF ( NUITEM .EQ. 3 ) THEN
               CALL ETECOD(1,'B')
            ELSE
               CALL ETECOD(1,'H')
            ENDIF
C        ===
         ELSE
            CALL TILT
         ENDIF
C
C
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         IF ( INQITE(1,3) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LA DROITE',M)
         IF ( INQITE(1,4) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LA GAUCHE',M)
         IF ( INQITE(1,6) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LE HAUT',M)
         IF ( INQITE(1,7) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LE BAS',M)
         CALL SUBARB(1)
         NR = 0
         RETURN 1
C
C
      ELSE IF ( CODE .EQ. 'X' ) THEN
         CALL ALLCOD(2,CODE)
         IF ( INQITE(1,3) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LA DROITE',M)
         IF ( INQITE(1,4) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LA GAUCHE',M)
         IF ( INQITE(1,6) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LE HAUT',M)
         IF ( INQITE(1,7) ) CALL MESAG0( 'DESSIN DE REFEXX',
     +                                   'VERS LE BAS',M)
C
         CALL MESAG0('DESSIN DE REFEXX', 'AFFICHE TOI',M)
         CALL ETECOD(2,CODE)
C
         GOTO 1
C
C
C ===
      ELSE
         CALL REFECO('>> REFE04: NON APPELABLE')
         GOTO 1
      ENDIF
      GOTO 1
      END
