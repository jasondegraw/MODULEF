      SUBROUTINE REFE16
C ======================================================================
C  INTERACTIF 'VERIF DU MAILLAGE'
C ======================================================================
C     ARDESHIR GOLGOLAB    INRIA JUIN 1988
C ======================================================================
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
      COMMON M(1)
      CHARACTER*20 ITEM,CODE,CODEAP,CAR*1
      REAL XT(2),YT(2)
      LOGICAL CUTOP
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C
   20 FORMAT(' >> UNIQUEMENT LES ELEMENTS INDIQUES SUR LE PLAN DE COUPE
     +PEUVENT ETRE INDIQUES')
C
      IMP = IINFO('I')
C      IPAS = 0
      IL = 0
C
      IF ( EQCUT(0)  .EQ. 0 .OR. EQCUT(0) .EQ. 2 ) THEN
         CUTOP = .FALSE.
      ELSE
         CUTOP = .TRUE.
      ENDIF
C
      CALL ADDARB(1,'VERIF DU MAILLAGE...')
      CALL DACTIV('G',1)
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
C
      CALL AFFMEN('VERIF DU MAILLAGE')
      CALL AFFMEN('MENU QUITTER')
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
    3 CALL HELP(CAR,'REFEXX',ITEM,*1)
C
C      L = LENSTR(ITEM)
C
      IF ( CODE .EQ. 'LOUP' ) THEN
         IF ( .NOT. CUTOP ) THEN
            CALL BIP(1)
            CALL REFECO('>> OPTION INUTILISABLE SI PAS DE' //
     +      ' PLAN DE COUPE VISIBLE')
            GOTO 1
         ENDIF
C
         CALL ALLCOD(1,CODE)
         CALL EFFFEG(2)
         CALL LOCATE(2,1,1)
         CALL PRTEXT(2,'>> INDIQUER UN ELEMENT A LA SOURIS')
         CALL RACTIV('G',1)
C         IPAS = 1
C
    2    CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
C
         IF ( NUFEN .NE. 0 ) THEN
            CALL DACTIV('G',1)
            CALL EFFFEG(2)
            CALL ETECOD(1,'LOUP' )
            GOTO 3
         ENDIF
C
         CALL EFFFEG(2)
         CALL PRTEXT(2,'> JE CHERCHE L''ELEMENT')
         CALL CONO3D(X,Y,Z,IPELEM,NUFAC,IREFAC,M)
         CALL EFFFEG(2)
         CODEAP = CODE
         IF ( NUFAC .NE. -3 ) THEN
            CALL REFECO('> L''ELEMENT N''EST PAS SUR LE PLAN DE COUPE')
            IL = 0
            CALL BIP(1)
            WRITE(IMP,20)
            GOTO 2
         ELSE
            CALL DEFMFG(3,XMIF(5),XMAF(5),YMIF(5),YMAF(5),0.,0.,0.,0.)
            CALL MESAG0('LOUPE DE REFEXX','AFFICHE ELEMENT PNT',M)
            IL = 1
            GOTO 2
         ENDIF
C
      ELSE IF ( CODE .EQ. 'DEFL' ) THEN
         CALL ALLCOD(1,CODE )
         I = 0
         CALL EFFFEG(2)
         CALL PRTEXT(2,'> DEFINISSEZ LES 2 COINS DE LA LOUPE')
         CALL INIMSQ(1)
         CALL INQMSQ(X1,X2,Y1,Y2)
         CALL DFMGRA(1,XMIF(1),XMAF(1),YMIF(1),YMAF(1))
         CALL RACTIV('G',1)
    4    CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
C
         IF ( NUFEG .EQ. 0 ) THEN
            CALL EFFFEG(2)
            CALL ETECOD(1,'DEFL')
            CALL DFMGRA(1,X1,X2,Y1,Y2)
            CALL DACTIV('G',1)
            GOTO 3
         ENDIF
         I = I + 1
         XT(I) = X
         YT(I) = Y
         IF ( I .EQ. 1 ) GOTO 4
         XMIF(5) = MIN(XT(1),XT(2))
         XMAF(5) = MAX(XT(1),XT(2))
         YMIF(5) = MIN(YT(1),YT(2))
         YMAF(5) = MAX(YT(1),YT(2))
         CALL DEFMFG(3,XMIF(5),XMAF(5),YMIF(5),YMAF(5),
     +                 XMIF(5),XMAF(5),YMIF(5),YMAF(5))
         CALL EFFFEG(3)
         CALL ETECOD(1,'DEFL')
         CALL DFMGRA(1,X1,X2,Y1,Y2)
         CALL RACTIV('G',1)
         CALL EFFFEG(2)
         IF ( CUTOP ) THEN
            ITEM = 'LOUPE SUR ELEMENT   '
            CODE = 'LOUP'
            CAR = 'A'
            GOTO 3
         ELSE
            GOTO 1
         ENDIF
C
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         CALL SUBARB(1)
         RETURN
C
      ELSE IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .EQ. 2 ) THEN
         CALL SUBARB(1)
         CALL ITEINI(1)
         RETURN
C
      ELSE IF  ( CODE .EQ. 'ISOQ' ) THEN
         IF ( .NOT. CUTOP ) THEN
            CALL BIP(1)
            CALL REFECO('>> OPTION INUTILISABLE SI PAS DE' //
     +      ' PLAN DE COUPE VISIBLE')
            GOTO 1
         ENDIF
C
         IF ( NCOLOR .LE. 2 ) THEN
            CALL BIP(1)
            CALL REFECO('> PAS D''ISO DE QUALITE SUR CE TERMINAL')
            GOTO 1
         ENDIF
         CALL ALLCOD(1,CODE)
         CALL MESAG0('DESSIN DE REFEXX','AFFICHE COUPE AVEC CRITER',M)
         CALL ETECOD(1,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'ANL' .OR. CODE .EQ. 'ANM' .OR.
     +          CODE .EQ. 'ANR'                           ) THEN
         IF ( IL .EQ. 0 ) THEN
            CALL BIP(1)
            CALL REFECO('> AUCUN ELEMENT DANS LA LOUPE')
            GOTO 1
         ENDIF
         IF ( CODE .EQ. 'ANR' ) THEN
            CALL ALLCOD(1,CODE )
            SPEED = 20.
         ELSE IF ( CODE .EQ. 'ANM' ) THEN
            CALL ALLCOD(1,CODE )
            SPEED = 50.
         ELSE
            CALL ALLCOD(1,CODE )
            SPEED = 100.
         ENDIF
C
         CALL MESAG0('LOUPE DE REFEXX','ANIME LA LOUPE',M)
C
         CALL ETECOD(1,CODE)
         IF ( CODEAP .EQ. 'LOUP' ) THEN
            CODE = CODEAP
            CAR = 'A'
            GOTO 3
         ELSE
            GOTO 1
         ENDIF
C
      ELSE IF ( CODE .EQ. 'ELNO' ) THEN
         CALL ALLCOD(1,CODE)
         CALL EFFFEG(2)
         IL = 0
         CALL INPINT(2,'> NUMERO DE L''ELEMENT: ',IPELEM)
         IF ( IPELEM .LE. 0 .OR. IPELEM .GT. NBRVOL ) THEN
            CALL REFECO('>> PAS D''ELEMENT DE CE NUMERO.')
            CALL ETECOD(1,CODE)
            GOTO 1
         ENDIF
         IL = 1
         CALL DEFMFG(3,XMIF(5),XMAF(5),YMIF(5),YMAF(5),0.,0.,0.,0.)
         CALL MESAG0('LOUPE DE REFEXX', 'AFFICHE ELEMENT NUM',M)
         CALL ETECOD(1,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'PONO' ) THEN
         CALL ALLCOD(1,CODE)
         CALL EFFFEG(2)
         IL = 0
         CALL INPINT(2,'> NUMERO DU POINT: ',IPNB)
         IF ( IPNB .LE. 0 ) THEN
            CALL REFECO('>> PAS DE NUMERO NEGATIF OU NUL.')
            CALL ETECOD(1,CODE)
            GOTO 1
         ENDIF
         IL = 1
         CALL MESAG0('LOUPE DE REFEXX', 'AFFICHE POINT NUMERO',M)
         CALL ETECOD(1,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'VONE' ) THEN
         CALL ALLCOD(1,CODE)
         CALL REFECO('> RECHERCHE DES ELEMENTS NEGATIFS')
         CALL MESAG0('LOUPE DE REFEXX', 'DESSINE LES ELEMENTS NEGATIFS'
     +                ,M)
         CALL REFECO(' ')
         CALL ETECOD(1,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'CRSU' ) THEN
         CALL ALLCOD (1,CODE)
         CALL EFFFEG(2)
         CALL INPRSP(2,'> CRITER INFERIEUR: ',CRINF)
         IF ( CRINF .LT. 1 ) THEN
            CALL REFECO('> LE CRITER INFERIEUR DOIT ETRE + GRAND QUE 1')
            CALL ETECOD(1,CODE)
            GOTO 1
         ENDIF
         CALL MESAG0('LOUPE DE REFEXX','DESSINE LES ELEMENTS MAUVAIS',M)
         CALL ETECOD(1,CODE)
         GOTO 1
C
C
C
      ELSE
         PRINT*,' >> APPLICATION NON INSTALLEE'
         GOTO 1
      ENDIF
      END
