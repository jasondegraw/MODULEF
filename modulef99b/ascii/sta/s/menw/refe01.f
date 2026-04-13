      SUBROUTINE REFE01(CHOIX,CCODE)
C ======================================================================
C BUT : INTERACTIF 'MENU PRINCIPAL' APPELE DEPUIS REFEGE
C ======================================================================
C ENTREE :
C     CHOIX : ITEM CHOISI DANS LE MENU PRINCIPAL
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AVRIL 1988
C ======================================================================
C
      COMMON M(1)
      CHARACTER*(*) CHOIX,CCODE
      CHARACTER*20 ITEM,CODE*20,CAR*1
      INTEGER BIDL(2)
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
      COMMON/ COMEPS / EPS
C
C
C
      CALL ADDARB(1,CHOIX)
    1 CALL RACTIV('M',2)
      CALL RACTIV('M',1)
C
      IF ( CCODE .EQ. 'AFRF' ) THEN
         CALL REFE07(M,NR,*100)
         RETURN
C
C ======================================================================
C
      ELSE IF ( CCODE .EQ. 'RFLO' ) THEN
         CALL REFE11(NR,*100)
         RETURN
C
C ======================================================================
      ELSE IF ( CCODE .EQ. 'CHRF' ) THEN
         CALL REFE14(M,NR,*100)
         RETURN
C
C ======================================================================
C
      ELSE IF ( CCODE .EQ. 'MV' ) THEN
         CALL AFFMEN('MODIFIER LA VISU')
         CALL AFFMEN('MENU QUITTER')
         IF (IOPTRA(1) .LT. 0 )
     +       CALL ALLCOD(1,'COP')
         IF ( REMPLI ) CALL ALLCOD(1,'REMP')
         IF ( LSTERE ) CALL ALLCOD(1,'STER' )
    3    CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
    5    CALL HELP(CAR,'REFEXX',ITEM,*3)
C
C
         IF ( ITEARB .EQ. 1 .OR. NUFEN .LE. 0 ) THEN
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'COP' ) THEN
            CALL INVCOD(1,'COP',ETAT)
            IOPTRA(1) = ABS(IOPTRA(1))
            IF ( ETAT ) IOPTRA(1) = -IOPTRA(1)
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'CCOP' ) THEN
            CALL ALLCOD(1,CODE)
            CALL EFFFEG(2)
            CALL INPRSP(2,'> CRITER DE COPLANERITE: ',EPS)
            EPS = -ABS(EPS)
            CALL ETECOD(1,CODE)
            CALL REFECO(' ')
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'RAF') THEN
            CALL ALLCOD(1,'RAF')
            CALL REFECO('> JE REDESSINE, PATIENTEZ UN INSTANT')
            CALL MESAG0('DESSIN DE REFEXX','RAFRAICHIS TOI',M)
            CALL ETECOD(1,'RAF')
            CALL EFFFEG(2)
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'RCAL') THEN
            CALL MESAG0('DESSIN DE REFEXX','RECALCULE TOUT',M)
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'PRPL') THEN
            CALL ALLCOD(1,'PRPL')
            CALL RACTIV('G',1)
            CALL REFECO('> INDIQUEZ UNE FACETTE A L''ECRAN')
    6       CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
            IF ( NUFEG .EQ. 0 ) THEN
               CALL REFECO(' ')
               CALL ETECOD(1,'PRPL')
               CALL DACTIV('G',1)
               GOTO 5
            ENDIF
            CALL CHAREF(X,Y,3,-1,IRET,BIDL,M)
            GOTO 6
C
         ELSE IF ( CODE .EQ. 'TOUR' ) THEN
            CALL REFE04(NR,*100)
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'REMP') THEN
            CALL INVCOD(1,'REMP', REMPLI )
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'Z+' ) THEN
            CALL ALLCOD(1,'Z+')
            CALL MESAG0('DESSIN DE REFEXX', 'PLUS PRES',M)
            CALL REFECO('> ATTENDEZ: JE DESSINE')
            CALL MESAG0('DESSIN DE REFEXX','AFFICHE TOI SI ZOOM',M)
            CALL EFFFEG(2)
            CALL ETECOD(1,'Z+')
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'Z-' ) THEN
            CALL ALLCOD(1,'Z-')
            CALL MESAG0('DESSIN DE REFEXX', 'PLUS LOIN',M)
            CALL REFECO('> ATTENDEZ: JE DESSINE')
            CALL MESAG0('DESSIN DE REFEXX','AFFICHE TOI SI ZOOM',M)
            CALL ETECOD(1,'Z-')
            CALL EFFFEG(2)
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'STD' ) THEN
            CALL ALLCOD(1,'STD')
            CALL REFECO('> JE DESSINE UNE VUE STANDARD')
            CALL MESAG0 ( 'DESSIN DE REFEXX',
     +                          'AFFICHE VUE STANDARD',M)
            CALL ETECOD(1,'STD')
            CALL EFFFEG(2)
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'PRE' ) THEN
            CALL ALLCOD(1,'PRE')
            CALL REFECO('> JE DESSINE LA VUE PRECEDANTE')
            CALL MESAG0 ( 'DESSIN DE REFEXX',
     +                          'AFFICHE LE DESSIN PRECEDANT',M)
            CALL EFFFEG(2)
            CALL ETECOD(1,'PRE')
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'SUI' ) THEN
            CALL ALLCOD(1,'SUI')
            CALL REFECO('> JE DESSINE LA VUE SUIVANTE')
            CALL MESAG0 ( 'DESSIN DE REFEXX',
     +                          'AFFICHE LE DESSIN SUIVANT',M)
            CALL EFFFEG(2)
            CALL ETECOD(1,'SUI')
            GOTO 3
C
         ELSE IF ( CODE .EQ. 'STER' ) THEN
            IF (INQITE(1,NUMCOD('STER','MODIFIER LA VISU')))THEN
               CALL MESAG0('DESSIN DE REFEXX','ANNULE VUE STEREO',M)
            ELSE
               CALL MESAG0('DESSIN DE REFEXX','VUE STEREO',M)
            ENDIF
            IF ( LSTERE ) THEN
               CALL ALLCOD(1,'STER')
            ELSE
               CALL ETECOD(1,'STER')
            ENDIF
            GOTO 3
C
C
         ELSE IF ( CODE .EQ. 'Z' ) THEN
            CALL ALLCOD(1,'Z')
            CALL REFECO('> INDIQUEZ 2 POINTS SUR L''ECRAN')
   4        CALL RACTIV('G',1)
C            CALL DACTIV('M',1)
C            CALL AFFMEN('ANNULER OPERATION')
            CALL GETABS(XZOOM(1),XZOOM(2),
     +                  NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
            IF ( NUFEN .NE. 0  ) THEN
               CALL DACTIV('G',1)
               CALL ETECOD(1,'Z')
               GOTO 5
            ENDIF
            IF ( NUFEG .EQ. 1 ) THEN
               CALL REFECO('> INDIQUEZ LE 2EME POINT')
               CALL GETABS(XZOOM(3),XZOOM(4),
     +                     NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
               IF ( NUFEN .NE. 0  ) THEN
                  CALL DACTIV('G',1)
                  CALL ETECOD(1,'Z')
                  GOTO 5
               ENDIF
               IF ( NUFEG .EQ. 1 ) THEN
                  CALL REFECO('> JE DESSINE LE ZOOM DEMANDE')
                  CALL MESAG0 ( 'DESSIN DE REFEXX',
     +                          'AFFICHE TOI AVEC ZOOM ECRAN',M)
                  CALL MESAG0 ( 'DESSIN DE REFEXX',
     +                          'AFFICHE TOI',M)
                  CALL EFFFEG(2)
                  CALL ETECOD(1,'Z')
                  CALL DACTIV('G',1)
                  CALL RACTIV('M',1)
                  CALL AFFMEN('MENU VALIDER')
                  GOTO 3
               ENDIF
            ENDIF
C           === ON N'A PAS POINTE DANS UNE FENETRE GRAPHIQUE ===
            GOTO 3
C
C
         ELSE IF ( CODE .EQ. 'RFTR') THEN
            CALL ADDARB(1,'REFERENCES TRACEES..')
            CALL REFE05(NR,*100)
            CALL TILT
C
C
C
         ELSE IF ( ITEARB .GT. 1 ) THEN
            CALL SUBARB(1)
            CALL ITEINI(1)
            RETURN
C
         ELSE IF ( CODE .EQ. 'Q' ) THEN
            CALL SUBARB(1)
            CALL ITEINI(1)
            RETURN
C
C
         ELSE IF ( CODE .EQ. 'TRAC' ) THEN
            CALL REFE03(NR,*100)
            GOTO 3
C
C
         ELSE IF ( CODE .EQ. 'COUP' ) THEN
            CALL REFE09(NR,*100)
            GOTO 3
C
C
         ELSE IF ( CODE .EQ. 'NUM' ) THEN
            CALL REFE18(NR,*100)
            GOTO 3
         ELSE
            CALL REFECO('APPLICATION NON INSTALLEE')
            GOTO 3
         ENDIF
C
C
C =====================================================================
C
      ELSE IF ( CCODE .EQ. 'INFO' ) THEN
         CALL AFFMEN('INFO SUR OBJET')
         CALL AFFMEN('MENU QUITTER')
    2    CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
         CALL HELP(CAR,'REFEXX',ITEM,*1)
C
         IF ( ITEARB .EQ. 1 .OR. NUFEN .LE. 0 ) THEN
            GOTO 2
         ELSE IF ( CODE .EQ. 'Q' .OR.
     +        ITEARB .EQ. 2 ) THEN
            CALL SUBARB(1)
            RETURN
C
         ELSE IF ( CODE .EQ. 'INFP' ) THEN
            CALL REFE02('P',NR,*100)
C
         ELSE IF ( ITEM .EQ. 'MODULEF' ) THEN
            CALL SUBARB(1)
            RETURN
C
         ELSE IF ( CODE .EQ. 'INFA' ) THEN
            CALL REFE06(M,NR,*100)
C
         ELSE IF ( CODE .EQ. 'INFG' ) THEN
            CALL MESAG0('DESSIN DE REFEXX', 'INFO GENERALE',M)
            GOTO 2
C
         ELSE
            CALL REFE02('F',NR,*100)
            RETURN
C
         ENDIF
      ELSE
         CALL REFECO('> NON PROGRAMME')
         CALL SUBARB(1)
         CALL ITEINI(1)
         RETURN
      ENDIF
C
C
  100 CALL RETOUR(NR,*1)
      END
