      SUBROUTINE REFE13(M,NFNOPO,NINOPO)
C =====================================================================
C INTERACTIF DE REFEXX 'TRANSFORMATION'
C ====================================================================
C ENTREE :
C     M : LE SUPER TABLEAU
C     NFNOPO , NINOPO : NUMERO DE FICHIER ET NIVEAU DE LA SDE NOPO
C =====================================================================
C   ARDESHIR GOLGOLAB  INRIA MAI 1988
C =====================================================================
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
      LOGICAL ITEST,ISORT,ETAT
      DIMENSION NNF(200),NNDSD(20),TRANS(12,10),ITYPE(10),M(*),BIDL(2)
      CHARACTER*20 ITEM,CODE,CAR*1,BUFFER*100,REP*3
C
   10 FORMAT(' >> DONNER LES 3 COMPOSANTES DU VECTEUR TRANSLATION:')
C   20 FORMAT(' > VX= ',$)
C   30 FORMAT(' > VY= ',$)
C   40 FORMAT(' > VZ= ',$)
   50 FORMAT(' >> DONNER L''EQUATION DU PLAN DE SYMETRIE :',/,
     +       '    EQUATION DE LA FORME: A*X + B*Y + C*Z + D = 0')
C   60 FORMAT(' > A= ',$)
C   70 FORMAT(' > B= ',$)
C   80 FORMAT(' > C= ',$)
C   90 FORMAT(' > D= ',$)
  100 FORMAT(' >> DONNER LES 3 COMPOSANTES DU VECTEUR DIRECTEUR DE',
     +       ' L''AXE DE ROTATION:')
  110 FORMAT(' >> COORDONNEES D''UN POINT DE L''AXE DE ROTATION:')
C  120 FORMAT(' >> ANGLE DE ROTATION EN DEGRES = ',$)
C  130 FORMAT(' > X=',$)
C  140 FORMAT(' > Y=',$)
C  150 FORMAT(' > Z=',$)
  160 FORMAT(' >> DONNER LES 3 COEFFICIENTS DE LA DILATATION:')
C  170 FORMAT(' > CX= ',$)
C  180 FORMAT(' > CY= ',$)
C  190 FORMAT(' > CZ= ',$)
  200 FORMAT(' >> DONNER LES COORDONNEES DU POINT FIXE:')
C  210 FORMAT(' >> NOMBRE DE NUMEROS DE REFERENCE A CHANGER: ',$)
  220 FORMAT(' >> WARNING NOMBRE MAXI = 100 : RETOUR')
C  230 FORMAT(' >> I2, --> ANCIEN ET NOUVEAU NUMEROS: ',$)
C  240 FORMAT(' -- NOMBRE DE NUMEROS DE SOUS DOMAINE A CHANGER: ',$)
  250 FORMAT(' >> RIEN A EXECUTER !')
  260 FORMAT(' >> TRASFORMATION AFFINE DE LA FORME :',/,
     +       '      A(3,3) * X  +  B --> X''',/,
     +       ' > DONNER LES 9 VALEURS DE LA MATRICE DE TRANSFORMATION ',
     +       '( LIGNE PAR LIGNE ):')
  270 FORMAT('> A(',I1,',',I1,') = ')
  280 FORMAT(' > DONNER LES 3 COMPOSANTES DU VECTEUR B:')
  290 FORMAT(' > B(',I1,') = ')
C  300 FORMAT(' > NOMBRE DE NUMEROS DE FRONTIERES A CHANGER: ',$)
C  310 FORMAT(' > ANCIEN ET NOUVEAU NUMERO: ',$)
C  320 FORMAT(' > NOMBRE DE NUMEROS DE SOUS DOMAINES A CHANGER: ',$)
  330 FORMAT(' >> WARNING REFE13 : MAXIMUM 100 NUMEROS DE REFERENCES')
  340 FORMAT(' >> WARNING REFE13 : MAXIMUM 10 NUMEROS DE SOUS DOMAINE')
  350 FORMAT(' > ',I2,' COMMANDES ANNULEES')
  360 FORMAT(' >> DERNIERE OPERATION DEMANDEE ANNULEE')
  370 FORMAT(' >> PAS DE COMMANDE EN MEMOIRE')
  380 FORMAT(' >> INVERSION DES SENS DES ELEMENTS/ETAT PRECEDANT')
  390 FORMAT(' >> MODE ACTUEL : INVERSION')
  400 FORMAT(' >> MODE ACTUEL : PAS D''INVERSION')
  500 FORMAT('> VECTEUR :',G13.5,',',G13.5,',',G13.5)
C
      IMP = IINFO('I')
C
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL DACTIV('G',3)
C
      CALL ADDARB(1,'TRANSFORMATION...')
      CALL AFFMEN('TRANSFORMATION')
      CALL AFFMEN('MENU TRANSFO')
C
      ITRANS = 0
      LREF = 0
      LSD = 0
      INVER = 0
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
   14 CALL HELP(CAR,'REFEXX',ITEM,*1)
C
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         CALL SUBARB(1)
         CALL ITEINI(1)
         RETURN
C
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         CALL SUBARB(1)
         RETURN
C
      ELSE IF ( CODE .EQ. 'TRAN' ) THEN
         CALL ALLCOD (1,CODE)
         ITRANS = ITRANS + 1
         ITYPE(ITRANS) = 1
         DO 2 I = 1 , 3
            IF ( I .EQ. 1 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'>SUIVANT X :',TRANS(I,ITRANS))
            ELSE IF ( I.EQ. 2 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'>SUIVANT Y :',TRANS(I,ITRANS))
            ELSE
               CALL EFFFEG(2)
               CALL INPRSP(2,'>SUIVANT Z :',TRANS(I,ITRANS))
            ENDIF
    2    CONTINUE
         CALL ETECOD(1,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'SYM' ) THEN
         CALL ALLCOD(1,CODE)
         ITRANS = ITRANS + 1
         ITYPE(ITRANS) = 2
         WRITE(IMP,50)
         DO 3 I = 1 , 4
            IF ( I .EQ. 1 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> COEF DE X : A=',TRANS(I,ITRANS))
            ELSE IF ( I .EQ. 2 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> COEF DE Y : B=',TRANS(I,ITRANS))
            ELSE IF ( I .EQ. 3 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> COEF DE Z : C=',TRANS(I,ITRANS))
            ELSE
               CALL EFFFEG(2)
               CALL INPRSP(2,'> LA CONSTANTE: D=',TRANS(I,ITRANS))
            ENDIF
    3    CONTINUE
         INVER = MOD(INVER+1,2)
         CALL ETECOD(1,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'ROT' ) THEN
         CALL ALLCOD(1,CODE )
         ITRANS = ITRANS + 1
         ITYPE(ITRANS) = 3
         WRITE(IMP,100)
         DO 4 I = 1 , 3
            IF ( I .EQ. 1 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> VECTEUR AXE SUIVANT X=',TRANS(I,ITRANS))
            ELSE IF ( I.EQ. 2 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> VECTEUR AXE SUIVANT Y=',TRANS(I,ITRANS))
            ELSE
               CALL EFFFEG(2)
               CALL INPRSP(2,'> VECTEUR AXE SUIVANT Z=',TRANS(I,ITRANS))
            ENDIF
   4     CONTINUE
C
         WRITE(IMP,110)
         DO 5 I = 1 , 3
            IF ( I .EQ. 1 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> POINT FIXE EN X=',TRANS(I+3,ITRANS))
            ELSE IF ( I.EQ. 2 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> POINT FIXE EN Y=',TRANS(I+3,ITRANS))
            ELSE
               CALL EFFFEG(2)
               CALL INPRSP(2,'> POINT FIXE EN Z=',TRANS(I+3,ITRANS))
            ENDIF
    5    CONTINUE
C
         CALL EFFFEG(2)
         CALL INPRSP(2,'> ANGLE DE ROTATION: ',TRANS(7,ITRANS))
         CALL ETECOD(1,CODE )
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'DIL' ) THEN
         CALL ALLCOD(1,CODE)
         ITRANS = ITRANS + 1
         ITYPE(ITRANS) = 4
         WRITE(IMP,160)
         DO 6 I = 1 , 3
            IF ( I .EQ. 1 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> DILATATION SUIVANT X=',TRANS(I,ITRANS))
            ELSE IF ( I.EQ. 2 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> DILATATION SUIVANT Y=',TRANS(I,ITRANS))
            ELSE
               CALL EFFFEG(2)
               CALL INPRSP(2,'> DILATATION SUIVANT Z=',TRANS(I,ITRANS))
            ENDIF
    6    CONTINUE
C
         WRITE(IMP,200)
         DO 7 I = 1 , 3
            IF ( I .EQ. 1 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> POINT FIXE EN X=',TRANS(I+3,ITRANS))
            ELSE IF ( I.EQ. 2 ) THEN
               CALL EFFFEG(2)
               CALL INPRSP(2,'> POINT FIXE EN Y=',TRANS(I+3,ITRANS))
            ELSE
               CALL EFFFEG(2)
               CALL INPRSP(2,'> POINT FIXE EN Z=',TRANS(I+3,ITRANS))
            ENDIF
    7    CONTINUE
         CALL ETECOD(1,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'INVS' ) THEN
         CALL ALLCOD(1,CODE)
         INVER = MOD(INVER+1,2)
         WRITE(IMP,380)
         IF ( INVER .EQ. 0 ) THEN
            CALL REFECO('>INVERSION ANNULEE')
         ELSE
            CALL REFECO('>INVERSION OK')
         ENDIF
         CALL ETECOD(1,CODE)
         GOTO 1
C
C
C
      ELSE IF ( CODE .EQ. 'ANNT' ) THEN
         IF ( ITRANS .EQ. 0 ) THEN
            CALL REFECO('> AUCUNE TRANSFORMATION DEMANDEE')
         ELSE
            BUFFER = ' '
            WRITE(BUFFER,350) ITRANS
            CALL REFECO(BUFFER)
         ENDIF
         ITRANS = 0
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'ANN' ) THEN
         IF ( ITRANS .EQ. 0 ) THEN
            CALL REFECO('> AUCUNE TRANSFORMATION DEMANDEE')
         ELSE
            CALL REFECO('> DERNIERE OPERARTION ANNULEE')
            ITRANS = MAX(0, ITRANS - 1 )
         ENDIF
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'AUTR' ) THEN
         CALL ALLCOD(1,CODE)
         WRITE(IMP,260)
         ITRANS = ITRANS + 1
         ITYPE(ITRANS) = 10
         K = 0
         DO 8 I = 1 , 3
            DO 9 J = 1 , 3
               K = K + 1
               BUFFER = ' '
               WRITE(BUFFER,270) I,J
               LONG = LENSTR(BUFFER)
               CALL EFFFEG(2)
               CALL INPRSP(2,BUFFER(1:LONG+1),TRANS(K,ITRANS))
    9       CONTINUE
    8    CONTINUE
         WRITE(IMP,280)
         DO 11 I = 1, 3
            K = K + 1
            BUFFER = ' '
            WRITE(BUFFER,290) I,J
            LONG = LENSTR(BUFFER)
            CALL EFFFEG(2)
            CALL INPRSP(2,BUFFER(1:LONG+1),TRANS(K,ITRANS))
   11    CONTINUE
         CALL ETECOD(1,CODE)
         GOTO 1
C
C
      ELSE IF ( CODE .EQ. 'X' ) THEN
         IF ( ITRANS .EQ. 0 ) THEN
            WRITE(IMP,250)
            GOTO 1
         ENDIF
         CALL ALLCOD(2,CODE)
         CALL MODNOP(M,0,NINOPO,0,NINOPO,ITRANS,ITYPE,TRANS,
     +               INVER,LREF,NNF,LSD,NNDSD)
         CALL MESAG0('DESSIN DE REFEXX', 'MET A JOUR TES COORDONNEES',M)
         CALL INITRA
         CALL MESAG0('DESSIN DE REFEXX', 'AFFICHE TOI PREMIERE FOIS',M)
         CALL ETECOD(2,CODE)
         ITRANS = 0
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'V' ) THEN
         CALL ALLCOD(2,CODE)
         CALL EFFFEG(2)
         CALL INPRSP(2,'COMPOSANTE VX: ',VB(1))
         CALL EFFFEG(2)
         CALL INPRSP(2,'COMPOSANTE VY: ',VB(2))
         CALL EFFFEG(2)
         CALL INPRSP(2,'COMPOSANTE VZ: ',VB(3))
         CALL ETECOD(2,CODE)
         CALL EFFFEG(2)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'VVEC' ) THEN
         CALL ALLCOD(2,CODE)
         CALL EFFFEG(2)
         BUFFER = ' '
         WRITE(BUFFER,500) VB
         CALL PRTEXT(2,BUFFER)
         CALL ETECOD(2,CODE)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'BPO' ) THEN
         CALL ALLCOD(1,CODE)
         CALL RACTIV('G',1)
   15    CONTINUE
         CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
         IF ( NUFEG .EQ. 0 ) THEN
            CALL ETECOD(1,'BPO')
            CALL DACTIV('G',1)
            IF ( CODE .EQ. 'BPO' ) THEN
               GOTO 1
            ELSE
               GOTO 14
            ENDIF
         ENDIF
         CALL INIMSQ(1)
         CALL CONO3D(X,Y,Z,IPNB,IFACB,IREFPN,M)
         IF ( IFACB .LE. 0 ) THEN
            CALL BIP(1)
            GOTO 15
         ENDIF
         CALL MESAG0('DESSIN DE REFEXX','BOUGE LE POINT',M)
         GOTO 15
C
      ELSE IF ( CODE .EQ. 'BPX' ) THEN
         CALL ALLCOD(1,CODE)
         CALL RACTIV('G',1)
         CALL EFFFEG(2)
         CALL INPINT(2,'REFERENCE DES POINTS CONCERNES: ',IPREF)
         CALL EFFFEG(2)
         CALL INPRSP(2,'COORDONNEE X DE CES POINTS: ',COORX)
   51    CONTINUE
         CALL EFFFEG(2)
         CALL INPTXT(2,'EXECUTER (OUI/NON)? ',REP)
         CALL CORREC(REP)
         IF ( REP .EQ. 'OUI' ) THEN
            CALL REFECO('ON EXECUTE ...')
            IPNB = IPREF
            CRINF = COORX
            CALL MESAG0('DESSIN DE REFEXX','BOUGE LES X',M)
            CALL ETECOD(1,'BPX')
            GOTO 1
         ELSE IF ( REP .EQ. 'NON' ) THEN
            CALL REFECO('ON ABANDONNE')
            CALL ETECOD(1,'BPX')
            GOTO 1
         ELSE
            CALL BIP(1)
            GOTO 51
         ENDIF
C
      ELSE IF ( CODE .EQ. 'BPY' ) THEN
         CALL ALLCOD(1,CODE)
         CALL RACTIV('G',1)
         CALL EFFFEG(2)
         CALL INPINT(2,'REFERENCE DES POINTS CONCERNES: ',IPREF)
         CALL EFFFEG(2)
         CALL INPRSP(2,'COORDONNEE Y DE CES POINTS: ',COORX)
   52    CONTINUE
         CALL EFFFEG(2)
         CALL INPTXT(2,'EXECUTER (OUI/NON)? ',REP)
         CALL CORREC(REP)
         IF ( REP .EQ. 'OUI' ) THEN
            CALL REFECO('ON EXECUTE ...')
            IPNB = IPREF
            CRINF = COORX
            CALL MESAG0('DESSIN DE REFEXX','BOUGE LES Y',M)
            CALL ETECOD(1,'BPY')
            GOTO 1
         ELSE IF ( REP .EQ. 'NON' ) THEN
            CALL REFECO('ON ABANDONNE')
            CALL ETECOD(1,'BPY')
            GOTO 1
         ELSE
            CALL BIP(1)
            GOTO 52
         ENDIF
C
      ELSE IF ( CODE .EQ. 'BPZ' ) THEN
         CALL ALLCOD(1,CODE)
         CALL RACTIV('G',1)
         CALL EFFFEG(2)
         CALL INPINT(2,'REFERENCE DES POINTS CONCERNES: ',IPREF)
         CALL EFFFEG(2)
         CALL INPRSP(2,'COORDONNEE Z DE CES POINTS: ',COORX)
   53    CONTINUE
         CALL EFFFEG(2)
         CALL INPTXT(2,'EXECUTER (OUI/NON)? ',REP)
         CALL CORREC(REP)
         IF ( REP .EQ. 'OUI' ) THEN
            CALL REFECO('ON EXECUTE ...')
            IPNB = IPREF
            CRINF = COORX
            CALL MESAG0('DESSIN DE REFEXX','BOUGE LES Z',M)
            CALL ETECOD(1,'BPZ')
            GOTO 1
         ELSE IF ( REP .EQ. 'NON' ) THEN
            CALL REFECO('ON ABANDONNE')
            CALL ETECOD(1,'BPZ')
            GOTO 1
         ELSE
            CALL BIP(1)
            GOTO 53
         ENDIF
C
      ELSE IF ( CODE .EQ. 'RAF' ) THEN
         CALL EFFFEG(2)
         CALL ALLCOD(1,CODE)
         CALL REFECO('> JE REDESSINE, PATIENTEZ UN INSTANT')
         CALL MESAG0('DESSIN DE REFEXX','RAFRAICHIS TOI',M)
         CALL ETECOD(1,CODE)
         CALL EFFFEG(2)
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'PRPL' ) THEN
         CALL ALLCOD(1,CODE)
         CALL RACTIV('G',1)
         CALL REFECO('> INDIQUEZ UNE FACETTE A L''ECRAN')
   16    CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
         IF ( NUFEG .EQ. 0 ) THEN
            CALL REFECO(' ')
            CALL ETECOD(1,'PRPL')
            CALL DACTIV('G',1)
            GOTO 14
         ENDIF
         CALL CHAREF(X,Y,3,-1,IRET,BIDL,M)
         GOTO 16
C
C
      ELSE
         PRINT*,'APPLICATION NON INSTALLEE'
         GOTO 1
      ENDIF
      END
