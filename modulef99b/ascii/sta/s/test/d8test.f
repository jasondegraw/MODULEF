       PROGRAM D8TEST
C ======================================================================
C BUT: CE PROGRAMME TESTE LA BIBLIOTHEQUE F3D DE MODULEF (GRAPHIQUE)
C ======================================================================
C
       INTEGER MAXXI,NBRES
       PARAMETER(MAXXI=100)
       REAL X,Y,DELMIN,DELMAX,EPS
       CHARACTER*80 INTEXT,MINUSC*1
       INTEGER NBMAX,NBCIN
       PARAMETER(NBMAX=80)
       REAL XX(MAXXI),YY(MAXXI),REEL,DELTAX,DELTAY
       INTEGER INTG,TESTE,NTESTE
       LOGICAL BOOL
       INTEGER PARI(10),PARO(10),DEVIC
       INTEGER NBCMAX,I,J,K,IJK,N,RES,ICONT,MINI,MAXI,ITYP
       INTEGER NBCLIK,MOUSE(16)
       PARAMETER(NBCMAX=6666)
       CHARACTER*80 BUF
       REAL R1(0:12),V1(0:12),B1(0:12) ,EMIN,EMAX,PI
       REAL MINR,MAXR
       REAL SENS,TAILLE,EPAIS,RR,VV,BB,A,XXX,RR1,VV1,BB1
       INTEGER JEUX,MXQATX,NBCOLO,NBCOL,NOM
       REAL R(0:NBCMAX),V(0:NBCMAX),B(0:NBCMAX)
       REAL ROLD(0:NBCMAX),VOLD(0:NBCMAX),BOLD(0:NBCMAX)
       REAL XMIN,XMAX,YMIN,YMAX
       LOGICAL F1,F2,F3,IN
       CHARACTER*80 STRING
C=============================================================
      INTEGER LECT,IMPR
      INTEGER LM
      PARAMETER(LM=10000)
      COMMON SUPTAB(LM)
      INTEGER SUPTAB
      LOGICAL MODULF
      PARAMETER(MODULF=.TRUE.)
C     ATTENTION LAISSER CE PARAMETER A LA 2IEME LIGNE
      EXTERNAL IINFO
      INTEGER IINFO
C============================================================
       DATA R1/0.5,1.,0.,0.,1.,1.,0.,0.5,0. ,0. ,0.5,0.5,0. /
       DATA V1/0.5,0.,1.,0.,1.,0.,1.,0. ,0.5,0. ,0.5,0. ,0.5/
       DATA B1/0.5,0.,0.,1.,0.,1.,1.,0. ,0. ,0.5,0. ,0.5,0.5/
       DATA PI/3.1415926/
       DATA EPS/1.E-5/
      CALL ESPION('D8TEST')
      IF(.NOT.MODULF)THEN
        LECT=5
        IMPR=6
      ELSE
        CALL INITIS(SUPTAB,LM,0,0)
        IMPR=IINFO('I')
        LECT=IINFO('L')
      ENDIF
       DEVIC=0
2      CONTINUE
       CALL DEFDEV(DEVIC,PARO,PARI,STRING)
       PRINT*,'PARAMETRES SORTI PAR DEFDEV:'
       PRINT*,'DEVIC=',DEVIC
       PRINT*,'PARO=',PARO
       PRINT*,'PARI=',PARI
       PRINT*,'STRING="',STRING,'"'
       CALL  SZSCRN(XMIN,XMAX,YMIN,YMAX)
1      CONTINUE
       WRITE(IMPR,*)'QUE VOULEZ VOUS TESTER:'
     $       ,'-2=CHANGEMENT DE DEVICE -1=FINIR'
     $       ,' 0=TOUT,1=OUTPUT,2=INPUT,3=INQUIR,4=SEGMENTS'
       READ(LECT,*,ERR=1,END=4)TESTE
       PRINT *,' TESTE = ', TESTE
       IF(TESTE.EQ.1)THEN
         WRITE(IMPR,*)'NUMERO DU TESTE A EFFECTUER OU 0 POUR TOUS'
         WRITE(IMPR,*)'    1 =TEST EPAISSEUR DES TRAITS'
         WRITE(IMPR,*)'    2 =TEST TAILLES DES TEXTES'
         WRITE(IMPR,*)'    3 =TEST CARACTERES CENTRES MARQUEURS'
         WRITE(IMPR,*)'    4 =TEST SENS DE TRACE DES TEXTES'
         WRITE(IMPR,*)'    5 =TEST TEXTE CENTRES'
         WRITE(IMPR,*)'    6 =TEST DE DEGRADE DE COULEUR DES TRAITS'
         WRITE(IMPR,*)'    7 =TEST DE DEGRADE DE COULEUR EN REMPLISSAGE'
         WRITE(IMPR,*)'    8 =TEST MODIFS DE LA TABLE DES COULEURS'
         WRITE(IMPR,*)'    9 =TEST COULEURS CUBE 5X5'
         WRITE(IMPR,*)'    10=TEST FILLING EFFACEMENT'
         WRITE(IMPR,*)'    11=TEST CENTRAGE DES TEXTES'
         READ(LECT,*,ERR=1,END=4)NTESTE
       ELSEIF(TESTE.EQ.2)THEN
         WRITE(IMPR,*)'NUMERO DU TESTE A EFFECTUER OU 0 POUR TOUS'
         WRITE(IMPR,*)'     1=GETXY'
         WRITE(IMPR,*)'     2=GETXYC'
         WRITE(IMPR,*)'     3=STROKE'
         WRITE(IMPR,*)'     4=CSTROK'
         WRITE(IMPR,*)'     5=GETEXT'
         WRITE(IMPR,*)'     6=GETNUM'
         READ(LECT,*,ERR=1,END=4)NTESTE
       ELSEIF(TESTE.EQ.4)THEN
         WRITE(IMPR,*)'NUMERO DU TESTE A EFFECTUER OU 0 POUR TOUS'
           WRITE(IMPR,*)'   1=TEST OUVERTURE DES SEGMENTS'
           WRITE(IMPR,*)'   2=TEST KILL DES SEGMENTS ET LEUR EXISTENCE'
           WRITE(IMPR,*)'   3=TEST PARCOURT DES NOMS DES SEGMENTS'
           WRITE(IMPR,*)'   4=TEST REMOVE ET DISPLAY DES SEGMENTS'
           WRITE(IMPR,*)'   5=TEST RE_OUVERTURE DES SEGMENTS'
           WRITE(IMPR,*)'   6=TEST HIGHLIGHTING DES SEGMENTS'
         READ(LECT,*,ERR=1,END=4)NTESTE
       ELSEIF(TESTE.EQ.-2)THEN
         CALL ENDDEV(ABS(DEVIC))
         DEVIC=0
         GOTO 2
       ELSEIF(TESTE.EQ.-1)THEN
         CALL ENDDEV(ABS(DEVIC))
         STOP
       ENDIF
       GOTO 3
4      CONTINUE
       CALL ENDDEV(ABS(DEVIC))
       STOP
3      CONTINUE
C-----------------------------------------------------------------------
       IF(TESTE.EQ.0.OR.TESTE.EQ.3)THEN
       WRITE(IMPR,*)'************ TESTE DES INQUIRES  **************'
       CALL  SZSCRN(XMIN,XMAX,YMIN,YMAX)
       WRITE(IMPR,*)'DIMENTIONS DE L''ECRAN: XMIN=',XMIN,' XMAX=',XMAX
     $                              ,' YMIN=',YMIN,' YMAX=',YMAX
       CALL  INQFNT(XMIN,XMAX,YMIN,YMAX)
       WRITE(IMPR,*)'FENETRE COURANTE: XMIN=',XMIN,' XMAX=',XMAX
     $                        ,' YMIN=',YMIN,' YMAX=',YMAX
       CALL  INQMSQ(XMIN,XMAX,YMIN,YMAX)
       WRITE(IMPR,*)'MASQUE COURANT: XMIN=',XMIN,' XMAX=',XMAX
     $                      ,' YMIN=',YMIN,' YMAX=',YMAX
       CALL INQMQT(MXQATX)
       IF(MXQATX.EQ.0)THEN
         WRITE(IMPR,*)' LA QUALITEE MAXI DU TEXTE EST HARD_WARE'
       ELSE
         WRITE(IMPR,*)'LA QUALITEE MAXI DU TEXTE EST SOFT_WARE'
       ENDIF
       CALL INQCUR(IN)
       IF(IN)THEN
         WRITE(IMPR,*)'LE TERMINAL A DES ENTREES ASSOCIEES'
         CALL SZSCRI(XMIN,XMAX,YMIN,YMAX)
         WRITE(IMPR,*)
     +     'ECRAN D''ENTREE: XMIN=',XMIN,' XMAX=',XMAX
     +     ,' YMIN=',YMIN,' YMAX=',YMAX
         CALL INQCRC(NBCLIK,MOUSE)
         WRITE(IMPR,*)'IL Y A',NBCLIK,' BOUTONS A LA SOURIS'
         DO 87655 I=1,NBCLIK
           WRITE(IMPR,*)'   BOUTON',I,' CODE=',MOUSE(I)
87655    CONTINUE
       ELSE
         WRITE(IMPR,*)'LE TERMINAL N''A PAS D''ENTREES ASSOCIEES'
       ENDIF
       CALL INQFAC(F1)
       IF(F1)THEN
         WRITE(IMPR,*)'LE TERMINAL A L''EFFACEMENT SELECTIF'
       ELSE
         WRITE(IMPR,*)'LE TERMINAL N''A PAS L''EFFACEMENT SELECTIF'
       ENDIF
       CALL INQCLP(F1,F2,F3)
       WRITE(IMPR,*)
     +     ' FLAG CLIP2=',F1,' FLAG CLIP3D=',F2,' FLAG CLIPZ=',F3
       CALL INBCOL(NBCOLO)
       NBCOL=MIN(NBCOLO-1,NBCMAX)
       WRITE(IMPR,*)'NOMBRE DE COULEURS POSSIBLES=',NBCOLO
       CALL INQCOL(RR,VV,BB)
       WRITE(IMPR,*)
     +   'RVB DE LA COULEUR COURANTE: R=',RR,' V=',VV,' B=',BB
       IF(NBCOLO.GT.NBCMAX)THEN
         PRINT*,'ATTENTION LA TABLE DE COULEURS EST TROP GRANDE'
         PRINT*,' POUR ETRE LUE EN ENTIER!'
         NBCOLO=NBCMAX
       ENDIF
       CALL INQTBC(R,V,B,0,NBCOL)
       CALL INQTBC(ROLD,VOLD,BOLD,0,NBCOL)
       DO 87656 I=0,NBCOL
         WRITE(IMPR,*)
     +  '       DATA  R(',I,')/',R(I),'/,V(',I,')/',V(I)
     +            ,'/B(',I,')/',B(I),'/'
87656  CONTINUE
       WRITE(IMPR,*)'COULEUR DU FOND: R=',R(0),' V=',V(0),' B=',B(0)
       CALL SETTBC(ROLD,VOLD,BOLD,0,NBCOL,RES)
       IF(RES.NE.0)THEN
         WRITE(IMPR,*)'TABLE DE COULEURS NON MODIFIABLE'
       ELSE
         WRITE(IMPR,*)'TABLE DE COULEURS  MODIFIABLE'
       ENDIF
       CALL INQSGM(I)
       IF(I.EQ.0)THEN
         WRITE(IMPR,*)'PAS DE GESTION DES SEGMENTS'
       ELSE
         WRITE(IMPR,*)'ON GERE',I,' SEGMENTS AU PLUS'
       ENDIF
       ENDIF
C-----------------------------------------------------------------------
C    DEMANDE LE NOMBRE DE SEGMENTS GERES }
       CALL INQSGM(I)
       IF((TESTE.EQ.0.OR.TESTE.EQ.4).AND.I.GT.0)THEN
C                     TESTE DES SEGMENTS
         SENS=0.
         TAILLE=0.5
         JEUX=0
         EPAIS=0.1
         CALL THICK(EPAIS)
         CALL CLEAN
         CALL LIMITS(0)
         CALL DRW3TX(TAILLE,SENS,JEUX)
         CALL MASQU2(-1.,11.,-1.,11.)
         IF(TESTE.EQ.0.OR.TESTE.EQ.4.AND.(NTESTE.EQ.1.OR.NTESTE.EQ.0))
     $     THEN
           WRITE(IMPR,*)'TEST OUVERTURE DES SEGMENTS'
           CALL CLEAN
           CALL LIMITS(0)
           CALL DRW3TX(TAILLE,SENS,JEUX)
           CALL MASQU2(-1.,11.,-1.,11.)
           DO 87657 NOM=1,9
             CALL KILLG(NOM)
             CALL SETCOL(R1(NOM),V1(NOM),B1(NOM))
             CALL OPENG(NOM)
                CALL D8TKAR(FLOAT(NOM),FLOAT(NOM),1.,1.,.TRUE.,0,
     $                     FLOAT(NOM),0.,0.)
             CALL CLOSEG
87657      CONTINUE
           CALL UPDATE
           DO 87658 NOM=1,9
C    TEST SI UN NOM EXISTE }
             CALL INQEXS(NOM,RES)
             IF(RES.EQ.0)THEN
               WRITE(IMPR,*)'O.K.: LE SEGMENT DE NOM:',NOM,': EXISTE'
             ELSE
               WRITE(IMPR,*)
     +         'ERREUR:LE SEGMENT DE NOM:',NOM,': N''EXISTE PAS'
             ENDIF
87658      CONTINUE
           CALL UPDATE
           CALL PPAUSE
           CALL CLEAN
         ENDIF
         IF(TESTE.EQ.0.OR.TESTE.EQ.4.AND.(NTESTE.EQ.2.OR.NTESTE.EQ.0))
     $     THEN
           WRITE(IMPR,*)'TEST KILL DES SEGMENTS ET LEUR EXISTENCE'
           WRITE(IMPR,*)'    ON DETRUIT LES SEGMENTS DE NOM PAIR'
           CALL CLEAN
           CALL LIMITS(0)
           CALL DRW3TX(TAILLE,SENS,JEUX)
           CALL MASQU2(-1.,11.,-1.,11.)
           DO 87659 NOM=1,9
             CALL KILLG(NOM)
             CALL SETCOL(R1(NOM),V1(NOM),B1(NOM))
             CALL OPENG(NOM)
                CALL D8TKAR(FLOAT(NOM),FLOAT(NOM),1.,1.,.TRUE.,0,
     $                     FLOAT(NOM),0.,0.)
             CALL CLOSEG
             CALL DSPLAY(NOM)
87659      CONTINUE
           CALL UPDATE
           DO 87660 NOM=1,9
             IF(MOD(NOM,2).EQ.0)THEN
               CALL KILLG(NOM)
             ENDIF
C    TEST SI UN NOM EXISTE }
             CALL INQEXS(NOM,RES)
             IF(MOD(NOM,2).EQ.0)THEN
               IF(RES.EQ.0)THEN
                 WRITE(IMPR,*)'ERREUR:LE SEGMENT DE NOM:',NOM,': EXISTE'
               ENDIF
             ELSE
               IF(RES.NE.0)THEN
                WRITE(IMPR,*)
     +          'ERREUR:LE SEGMENT DE NOM:',NOM,': N''EXISTE PAS'
               ELSE
                 WRITE(IMPR,*)'LE SEGMENT DE NOM:',NOM,': EXISTE'
               ENDIF
             ENDIF
87660      CONTINUE
           CALL UPDATE
           CALL PPAUSE
           CALL CLEAN
         ENDIF
         IF(TESTE.EQ.0.OR.TESTE.EQ.4.AND.(NTESTE.EQ.3.OR.NTESTE.EQ.0))
     $     THEN
           WRITE(IMPR,*)'TEST PARCOURT DES NOMS DES SEGMENTS'
           DO 87661 NOM=1,9
             CALL KILLG(NOM)
             CALL SETCOL(R1(NOM),V1(NOM),B1(NOM))
             CALL OPENG(NOM)
                CALL D8TKAR(FLOAT(NOM),FLOAT(NOM),1.,1.,.TRUE.,0,
     $                     FLOAT(NOM),0.,0.)
             CALL CLOSEG
             CALL DSPLAY(NOM)
87661      CONTINUE
           CALL UPDATE
           DO 87662 NOM=1,9
             IF(MOD(NOM,2).EQ.0)THEN
               CALL KILLG(NOM)
             ENDIF
87662      CONTINUE
C    INIT DE LA RECHERCHE }
           RES=1
           CALL INQNXS(NOM,RES)
123        CONTINUE
C    NOM SUIVANT }
           RES=0
C    PARCOURT DES NOMS DE TOUTS LES SEGMENTS }
           CALL INQNXS(NOM,RES)
           IF(RES.EQ.0)THEN
             WRITE(IMPR,*)'ON A TROUVER UN SEGMENT DE NOM:',NOM,':'
C    TEST SI UN NOM EXISTE }
             CALL INQEXS(NOM,RES)
             IF(RES.NE.0)THEN
               WRITE(IMPR,*)
     +         'ERREUR:LE SEGMENT DE NOM:',NOM,': N''EXISTE PAS'
             ENDIF
             IF(MOD(NOM,2).EQ.0)THEN
               WRITE(IMPR,*)'ERREUR:LE SEGMENT DE NOM:',NOM,': EXISTE'
             ENDIF
             GOTO 123
           ELSE
             WRITE(IMPR,*)'    IL N''Y A PLUS DE SEGMENTS'
           ENDIF
           CALL UPDATE
           CALL PPAUSE
           CALL CLEAN
         ENDIF
         IF(TESTE.EQ.0.OR.TESTE.EQ.4.AND.(NTESTE.EQ.4.OR.NTESTE.EQ.0))
     $     THEN
           WRITE(IMPR,*)'TEST  REMOVG ET DSPLAY DES SEGMENTS'
           CALL CLEAN
           CALL LIMITS(0)
           CALL DRW3TX(TAILLE,SENS,JEUX)
           CALL MASQU2(-1.,11.,-1.,11.)
           DO 87663 NOM=1,9
             CALL KILLG(NOM)
             CALL SETCOL(R1(NOM),V1(NOM),B1(NOM))
             CALL OPENG(NOM)
                CALL D8TKAR(FLOAT(NOM),FLOAT(NOM),1.,1.,.TRUE.,0,
     $                     FLOAT(NOM),0.,0.)
             CALL CLOSEG
             CALL DSPLAY(NOM)
87663      CONTINUE
           CALL UPDATE
C    INIT DE LA RECHERCHE }
           RES=1
           CALL INQNXS(NOM,RES)
125        CONTINUE
C    NOM SUIVANT }
           RES=0
C    PARCOURT DES NOMS DE TOUTS LES SEGMENTS }
           CALL INQNXS(NOM,RES)
           IF(RES.EQ.0)THEN
             IF(MOD(NOM,2).EQ.0)THEN
               CALL REMOVG(NOM)
             ENDIF
             GOTO 125
           ELSE
             WRITE(IMPR,*)
     +       '   IL N''Y A QUE LES SEGMENTS IMPAIRES DE VISIBLES'
           ENDIF
           CALL UPDATE
           CALL PPAUSE
C    INIT DE LA RECHERCHE }
           RES=1
           CALL INQNXS(NOM,RES)
124        CONTINUE
C    NOM SUIVANT }
           RES=0
C    PARCOURT DES NOMS DE TOUTS LES SEGMENTS }
           CALL INQNXS(NOM,RES)
           IF(RES.EQ.0)THEN
             IF(MOD(NOM,2).EQ.0)THEN
               CALL DSPLAY(NOM)
             ELSE
               CALL REMOVG(NOM)
             ENDIF
             GOTO 124
           ELSE
             WRITE(IMPR,*)
     +         '    IL N''Y A QUE LES SEGMENTS PAIRES DE VISIBLES'
           ENDIF
           CALL UPDATE
           CALL PPAUSE
           CALL CLEAN
         ENDIF
         IF(TESTE.EQ.0.OR.TESTE.EQ.4.AND.(NTESTE.EQ.5.OR.NTESTE.EQ.0))
     $     THEN
           WRITE(IMPR,*)'TEST RE_OUVERTURE DES SEGMENTS'
           CALL CLEAN
           CALL LIMITS(0)
           CALL DRW3TX(TAILLE,SENS,JEUX)
           CALL MASQU2(-1.,11.,-1.,11.)
           DO 87664 NOM=1,9
             CALL KILLG(NOM)
C    ON MET TOUT DANS LE SEGMENT 1 }
             CALL OPENG(1)
                CALL SETCOL(R1(NOM),V1(NOM),B1(NOM))
                CALL D8TKAR(FLOAT(NOM),FLOAT(NOM),1.,1.,.TRUE.,0,
     $                     FLOAT(NOM),0.,0.)
             CALL CLOSEG
87664      CONTINUE
           CALL DSPLAY(1)
           CALL UPDATE
           NOM=1
C    TEST SI UN NOM EXISTE }
           CALL INQEXS(NOM,RES)
           IF(RES.EQ.0)THEN
             WRITE(IMPR,*)'O.K.: LE SEGMENT DE NOM:',NOM,': EXISTE'
           ELSE
             WRITE(IMPR,*)
     +       'ERREUR:LE SEGMENT DE NOM:',NOM,': N''EXISTE PAS'
           ENDIF
           CALL UPDATE
C          ON ETEINT LE SEGMENT 1
           CALL REMOVG(1)
           CALL UPDATE
           PRINT*, 'TOUT DOIT ETRE ETEINT'
           CALL PPAUSE
C          ON RALLUME LE SEGMENT 1
           CALL DSPLAY(1)
           CALL UPDATE
           PRINT*,' ON DOIT VOIR LE SEGMENT 1 (PLUSIEUR RECTANGLES)'
           CALL PPAUSE
           CALL CLEAN
         ENDIF
         IF(TESTE.EQ.0.OR.TESTE.EQ.4.AND.(NTESTE.EQ.6.OR.NTESTE.EQ.0))
     $     THEN
           WRITE(IMPR,*)'TEST  HIGHLIGHTING DES SEGMENTS'
           CALL CLEAN
           CALL LIMITS(0)
           CALL DRW3TX(TAILLE,SENS,JEUX)
           CALL MASQU2(-1.,11.,-1.,11.)
           DO 87665 NOM=1,9
             CALL KILLG(NOM)
             CALL SETCOL(R1(NOM),V1(NOM),B1(NOM))
             CALL OPENG(NOM)
                CALL D8TKAR(FLOAT(NOM),FLOAT(NOM),1.,1.,.TRUE.,0,
     $                     FLOAT(NOM),0.,0.)
             CALL CLOSEG
             IF(MOD(NOM,2).EQ.0)THEN
               CALL HIGHLT(NOM,0)
             ELSE
               CALL HIGHLT(NOM,1)
             ENDIF
87665      CONTINUE
           CALL UPDATE
           WRITE(IMPR,*)
     +     ' IL N''Y A QUE LES SEGMENTS IMPAIRES EN HIGHLIGHTING'
           CALL UPDATE
           CALL PPAUSE
           DO 87666 NOM=1,9
             IF(MOD(NOM,2).EQ.0)THEN
               CALL HIGHLT(NOM,1)
             ELSE
               CALL HIGHLT(NOM,0)
             ENDIF
87666      CONTINUE
           WRITE(IMPR,*)
     +     ' IL N''Y A QUE LES SEGMENTS PAIRES EN HIGHLIGHTING'
           CALL UPDATE
           CALL PPAUSE
           CALL CLEAN
         ENDIF
       ENDIF
C-----------------------------------------------------------------------
       CALL INBCOL(NBCOLO)
       NBCOL=MIN(NBCOLO-1,NBCMAX)
       CALL INQTBC(R,V,B,0,NBCOL)
       CALL INQTBC(ROLD,VOLD,BOLD,0,NBCOL)
       CALL SETTBC(ROLD,VOLD,BOLD,0,NBCOL,RES)
       CALL CLIP(.TRUE.)
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.1.OR.NTESTE.EQ.0))THEN
       RR=R1(1)
       VV=V1(1)
       BB=B1(1)
       CALL SETCOL(RR,VV,BB)
       CALL CLEAN
       CALL LIMITS(0)
          WRITE(IMPR,*)'TEST EPAISSEUR DES TRAITS'
       SENS=0.
       JEUX=0
       TAILLE=0.5
       CALL DRW3TX(TAILLE,SENS,JEUX)
       EMAX=5.
       EMIN=0.1
       CALL MASQU2(0.,EMAX+EMIN,-1.,5.5)
       WRITE(BUF,'(''TEST EPAISSEUR TRAITS DE'',F4.1,'' A'',F4.1)')
     $           EMIN,EMAX
       INTG=34
       CALL TXT2D(BUF,INTG,EMIN,-.5)
       DO 87667 IJK = 0,4
         CALL DRAW3(IJK)
         EPAIS=EMIN
         DO 87668 I=1,50
           CALL THICK(EPAIS)
           CALL MOV2TO(EPAIS,FLOAT(IJK))
           CALL LIN2OF(0.,1.)
           EPAIS=EPAIS+0.1
87668    CONTINUE
87667  CONTINUE
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.2.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST TAILLES DES TEXTES'
       CALL CLEAN
       CALL THICK(EMIN)
       CALL LIMITS(0)
       X=2.
       Y=0.
       SENS=0.
       JEUX=0
       K=0
       CALL  INQFNT(XMIN,XMAX,YMIN,YMAX)
       CALL  MASQU2(XMIN,XMAX,YMIN,YMAX)
       DELTAX=0.
       DELTAY=0.
       INTG=17
       TAILLE=0.1
       CALL DRAW3(0)
       DO 87669 I=1,15
         Y=Y+1.5*TAILLE
         K=K+1
         WRITE(BUF,'(''TAILLE='',F8.3,''LJ'')')TAILLE
         RR=R1(MOD(K,6)+1)
         VV=V1(MOD(K,6)+1)
         BB=B1(MOD(K,6)+1)
         CALL SETCOL(RR,VV,BB)
         CALL D8TKAR(X-TAILLE*INTG*DELTAX,Y-TAILLE*DELTAY
     $             ,TAILLE*INTG,TAILLE,.FALSE.,1,RR,VV,BB)
         CALL DRW3TX(TAILLE,SENS,JEUX)
         CALL TXT2D(BUF,INTG,X,Y)
         TAILLE=TAILLE+0.1
87669  CONTINUE
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.3.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)' TESTE CARACTERES CENTRES MARQUEURS'
       EPAIS=0.1
       CALL THICK(EPAIS)
       CALL CLEAN
       CALL LIMITS(0)
       CALL  INQFNT(XMIN,XMAX,YMIN,YMAX)
       CALL  MASQU2(XMIN,XMAX,-1.,13.)
       SENS=0.
       TAILLE=0.5
       JEUX=0
       Y=0.
       K=0
       CALL DRAW3(0)
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL TXT2D('TESTE MARQUEURS X x 0 O o . * +',31,0.1,0.1)
       TAILLE=0.1
       DO 87670 I=1,10
         X=1.
         Y=Y+1.1
         WRITE(BUF,'(''TAILLE='',F8.3)')TAILLE
         K=K+1
         CALL DRW3TX(TAILLE,SENS,JEUX)
         CALL SETCOL(R1(MOD(K,6)+1),V1(MOD(K,6)+1),B1(MOD(K,6)+1))
         INTG=15
         X=X+1
         CALL TXT2D ('X',1,X,Y)
         X=X+1
         CALL TXT2D ('x',1,X,Y)
         X=X+1
         CALL TXT2D ('0',1,X,Y)
         X=X+1
         CALL TXT2D ('O',1,X,Y)
         X=X+1
         CALL TXT2D (MINUSC('O'),1,X,Y)
         X=X+1
         CALL TXT2D ('.',1,X,Y)
         X=X+1
         CALL TXT2D ('*',1,X,Y)
         X=X+1
         CALL TXT2D ('+',1,X,Y)
         CALL MOV2TO(X+1.,Y)
         CALL LIN2TO(X+3.,Y)
         CALL TXT2D(BUF,INTG,X+3.,Y)
         TAILLE=TAILLE+0.1
87670  CONTINUE
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.4.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TESTE SENS DE TRACE DES TEXTES'
       CALL CLEAN
       CALL LIMITS(0)
       CALL  INQFNT(XMIN,XMAX,YMIN,YMAX)
       DELTAX=XMAX-XMIN
       DELTAY=YMAX-YMIN
       CALL MASQU2(-DELTAX,DELTAX,-DELTAY,DELTAY)
       SENS=0.
       TAILLE=0.5
       JEUX=0
       EPAIS=0.1
       K=0
       CALL THICK(EPAIS)
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL DRAW3(0)
       A=0.
       DO 87671 I=1,16
         SENS=A/(PI/2.)
         K=K+1
         CALL SETCOL(R1(MOD(K,6)+1),V1(MOD(K,6)+1),B1(MOD(K,6)+1))
         CALL DRW3TX(TAILLE,SENS,JEUX)
         WRITE(BUF,'(''ANGLE ( DEGRES )='',F5.1)')A/PI*180.
         CALL TXT2D(BUF,22,COS(A),SIN(A))
         CALL MOV2TO(COS(A),SIN(A))
         CALL LIN2OF(TAILLE*27.*COS(A),TAILLE*27.*SIN(A))
         A=A+PI/8.
87671  CONTINUE
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.5.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TESTE TEXTES CENTRES'
       CALL CLEAN
       CALL LIMITS(0)
       CALL  INQFNT(XMIN,XMAX,YMIN,YMAX)
       CALL  MASQU2(XMIN,XMAX,YMIN,YMAX)
       SENS=0.
       TAILLE=0.6
       JEUX=0
       EPAIS=0.1
       K=0
       CALL THICK(EPAIS)
       INTG=25
       X=(XMAX+XMIN)/2.
       Y=(YMAX+YMIN)/3.
       DELTAX=0.5
       DELTAY=0.5
       CALL CTRTXT(DELTAX,DELTAY)
       CALL DRAW3(0)
       TAILLE=0.2
       DO 87672 I=1,9
         K=K+1
         Y=Y+1.5*TAILLE
         RR=R1(MOD(K,6)+1)
         VV=V1(MOD(K,6)+1)
         BB=B1(MOD(K,6)+1)
         CALL SETCOL(RR,VV,BB)
         CALL DRW3TX(TAILLE,SENS,JEUX)
         WRITE(BUF,'(''TEXTE CENTRE:TAILLE='',F3.1,''LJ'')')TAILLE
         CALL D8TKAR(X-TAILLE*INTG*DELTAX,Y-TAILLE*DELTAY
     $             ,TAILLE*INTG,TAILLE,.FALSE.,1,RR,VV,BB)
         CALL TXT2D(BUF,INTG,X,Y)
         TAILLE=TAILLE+0.1
87672  CONTINUE
       CALL CTRTXT(0.,0.)
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.6.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TESTE  DE COULEUR DES TRAITS'
       X=0.
       Y=0.
       SENS=0.
       TAILLE=0.5
       JEUX=0
       EPAIS=0.1
       CALL THICK(EPAIS)
       CALL CLEAN
       CALL LIMITS(0)
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL MASQU2(-0.2,2.5,0.,8.)
       CALL DRAW3(0)
       DO 87673 I=0,6
         Y=I
         X=0.
         XXX=0.
         DO 87674 J=0,10
            RR=XXX*R1(I)
            VV=XXX*V1(I)
            BB=XXX*B1(I)
            CALL SETCOL(RR,VV,BB)
            X=X+0.1
            CALL MOV2TO(X,Y)
            CALL LIN2OF(0.,0.9)
            XXX=XXX+0.1
87674    CONTINUE
         XXX=0.
         DO 87675 J=0,10
            RR=R1(I)+XXX*(1.-R1(I))
            VV=V1(I)+XXX*(1.-V1(I))
            BB=B1(I)+XXX*(1.-B1(I))
            CALL SETCOL(RR,VV,BB)
            X=X+0.1
            CALL MOV2TO(X,Y)
            CALL LIN2OF(0.,0.9)
            XXX=XXX+0.1
87675    CONTINUE
87673  CONTINUE
       CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
       CALL TXT2D('NOIR',4         ,0.1,7.)
        CALL MOV2TO(0.1,7.)
        CALL LIN2OF(0.,-0.3)
       CALL TXT2D('COULEUR PURE',12,1.1,7.)
        CALL MOV2TO(1.1,7.)
        CALL LIN2OF(0.,-0.3)
        CALL MOV2TO(1.2,7.)
        CALL LIN2OF(0.,-0.3)
       CALL TXT2D('BLANC',5        ,2.2,7.)
        CALL MOV2TO(2.2,7.)
        CALL LIN2OF(0.,-0.3)
       CALL TXT2D('DEGRADE DE COULEUR DES TRAITS',29,0.,7.5)
       CALL TXT2D('GRIS   ',7,-0.1,0.+0.5)
       CALL TXT2D('ROUGE  ',7,-0.1,1.+0.5)
       CALL TXT2D('VERT   ',7,-0.1,2.+0.5)
       CALL TXT2D('BLEU   ',7,-0.1,3.+0.5)
       CALL TXT2D('JAUNE  ',7,-0.1,4.+0.5)
       CALL TXT2D('MAGENTA',7,-0.1,5.+0.5)
       CALL TXT2D('CYAN   ',7,-0.1,6.+0.5)
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.7.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TESTE DEGRADE COULEUR EN REMPLISSAGE'
       X=0.
       Y=0.
       SENS=0.
       TAILLE=0.4
       JEUX=0
       EPAIS=0.1
       CALL THICK(EPAIS)
       CALL CLEAN
       CALL LIMITS(0)
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL MASQU2(-1.,8.,-0.2,2.5)
       CALL DRAW3(0)
       DO 87676 I=0,6
         X=I
         Y=0.
         XXX=0.
         DO 87677 J=0,10
            RR=XXX*R1(I)
            VV=XXX*V1(I)
            BB=XXX*B1(I)
            CALL SETCOL(RR,VV,BB)
            CALL INQCOL(RR1,VV1,BB1)
            CALL D8TPRX(R,V,B,NBCOL,RR,VV,BB,RR1,VV1,BB1)
            Y=Y+0.1
            CALL D8TKAR(X,Y,0.9,0.09,.TRUE.,0,RR,VV,BB)
            CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
            CALL D8TKAR(X,Y,0.9,0.09,.FALSE.,1,RR,VV,BB)
            XXX=XXX+0.1
87677    CONTINUE
         XXX=0.
         DO 87678 J=0,10
            RR=R1(I)+XXX*(1.-R1(I))
            VV=V1(I)+XXX*(1.-V1(I))
            BB=B1(I)+XXX*(1.-B1(I))
            CALL SETCOL(RR,VV,BB)
            CALL INQCOL(RR1,VV1,BB1)
            CALL D8TPRX(R,V,B,NBCOL,RR,VV,BB,RR1,VV1,BB1)
            Y=Y+0.1
            CALL D8TKAR(X,Y,0.9,0.09,.TRUE.,0,RR,VV,BB)
            CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
            CALL D8TKAR(X,Y,0.9,0.09,.FALSE.,1,RR,VV,BB)
            XXX=XXX+0.1
87678    CONTINUE
87676  CONTINUE
       TAILLE=0.4
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
       CALL TXT2D('NOIR',4         ,7.,0.1+0.05)
        CALL MOV2TO(7.,0.1+0.05)
        CALL LIN2OF(-0.3,0.)
       CALL TXT2D('COULEUR PURE',12,7.,1.1+0.05)
        CALL MOV2TO(7.,1.1+0.05)
        CALL LIN2OF(-0.3,0.)
        CALL MOV2TO(7.,1.2+0.05)
        CALL LIN2OF(-0.3,0.)
       CALL TXT2D('BLANC',5        ,7.,2.2+0.05)
        CALL MOV2TO(7.,2.2+0.05)
        CALL LIN2OF(-0.3,0.)
       CALL TXT2D('DEGRADE DE COULEUR EN REMPLISSAGE',33,0.,2.4)
       CALL TXT2D('GRIS   ',7,0.,-0.1)
       CALL TXT2D('ROUGE  ',7,1.,-0.1)
       CALL TXT2D('VERT   ',7,2.,-0.1)
       CALL TXT2D('BLEU   ',7,3.,-0.1)
       CALL TXT2D('JAUNE  ',7,4.,-0.1)
       CALL TXT2D('MAGENTA',7,5.,-0.1)
       CALL TXT2D('CYAN   ',7,6.,-0.1)
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.8.OR.NTESTE.EQ.0))THEN
        WRITE(IMPR,*)'TEST MODIFS DE LA TABLE DES COULEURS'
       SENS=0.
       TAILLE=0.25
       JEUX=0
       EPAIS=0.1
       CALL THICK(EPAIS)
       CALL CLEAN
       CALL LIMITS(0)
       CALL DRW3TX(TAILLE,SENS,JEUX)
       N=SQRT(FLOAT(NBCOL))+1
       CALL MASQU2(-1.,FLOAT(N+2),-1.,FLOAT(N+1))
       CALL DRAW3(0)
       K=0
       DO 87679 J=0,N
         DO 87680 I=0,N
           IF(K.LE.NBCOL)THEN
             CALL LIGH3(-1,-1,K)
             CALL INQCOL(RR,VV,BB)
             CALL D8TKAR(FLOAT(I),FLOAT(J),0.9,0.9,.TRUE.,1,RR,VV,BB)
             CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
             WRITE(BUF,'(I3.3)')K
             CALL TXT2D(BUF,3,FLOAT(I)+0.2,FLOAT(J)+0.2)
           ENDIF
           K=K+1
87680    CONTINUE
87679  CONTINUE
       CALL TXT2D('TOUTE LA TABLE DE COULEURS',27,-0.5,-0.5)
       CALL UPDATE
       CALL PPAUSE
C      MODIF DE LA TABLE DE COULEUR
       IF(RES.EQ.0)THEN
         DO 87681 I=0,NBCOL
           CALL INQTBC(RR,VV,BB,I,I)
           CALL INQTBC(RR1,VV1,BB1,NBCOL-I,NBCOL-I)
           CALL SETTBC(RR,VV,BB,NBCOL-I,NBCOL-I,RES)
           CALL SETTBC(RR1,VV1,BB1,I,I,RES)
87681    CONTINUE
C        VERIFICATION QUE L'ON RETROUVE LA MEME
         DO 87682 I=0,NBCOL
           CALL INQTBC(RR,VV,BB,I,I)
           IF(RR.NE.R(I).OR.VV.NE.V(I).OR.BB.NE.B(I))THEN
             WRITE(IMPR,*)'ERREUR A LA CASE',I,' ON Y TROUVE:'
     $             ,RR,VV,BB,' ON AURAIT DU Y TROUVER:'
     $             ,R(I),V(I),B(I)
           ENDIF
87682    CONTINUE
         CALL UPDATE
         CALL PPAUSE
         CALL CLEAN
C        RESTAURATION DE L'ANCIENNE
         CALL SETTBC(ROLD,VOLD,BOLD,0,NBCOL,RES)
         CALL INQTBC(R,V,B,0,NBCOL)
       ELSE
         WRITE(IMPR,*)'TABLE DE COULEUR NON MODIFIABLE'
         CALL CLEAN
       ENDIF
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.9.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST CUBE COULEUR 5X5 '
       X=0.
       Y=0.
       SENS=0.
       TAILLE=0.2
       JEUX=0
       EPAIS=0.1
       CALL THICK(EPAIS)
       CALL CLEAN
       CALL LIMITS(0)
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL MASQU2(-0.1,7.2,-1.,48.1)
       CALL DRAW3(0)
       BB=0.
       DO 87683 I=1,6
         VV=0.
         DO 87684 J=1,6
           RR=0.
           DO 87685 K=1,6
             CALL SETCOL(RR,VV,BB)
             CALL D8TKAR(X+RR*6.1,Y+VV*6.1,1.,1.,.TRUE.,0,RR,VV,BB)
             RR=RR+0.2
87685      CONTINUE
           VV=VV+0.2
87684    CONTINUE
         Y=Y+8.
         BB=BB+0.2
87683  CONTINUE
       TAILLE=0.2
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
       CALL TXT2D('TEST CUBE 5X5',13,0.,-0.5)
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
      IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.10.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST FILLING EFFACEMENT'
       SENS=0.
       TAILLE=0.2
       JEUX=0
       EPAIS=0.1
       CALL THICK(EPAIS)
       CALL CLEAN
       CALL LIMITS(0)
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL MASQU2(-1.,18.1,-1.,18.1)
       CALL DRAW3(0)
       BB=0.
       RR=0.2
       DO 87686 I=1,5
         VV=0.
         DO 87687 J=1,5
             CALL SETCOL(RR,VV,BB)
             CALL D8TKAR(RR*6.1,VV*6.1,10.*RR,10.*VV,.TRUE.,0,RR,VV,BB)
             CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
             CALL D8TKAR(RR*6.1,VV*6.1,10.*RR,10.*VV,.FALSE.,1,RR,VV,BB)
             VV=VV+0.2
87687    CONTINUE
         RR=RR+0.2
87686  CONTINUE
       TAILLE=0.2
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
       CALL TXT2D('TEST FILLING EFFACEMENT',23,0.,-0.5)
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.1.AND.(NTESTE.EQ.11.OR.NTESTE.EQ.0))
     + THEN
         WRITE(IMPR,*)'TESTE CENTRAGE DES TEXTES'
       CALL CLEAN
       CALL LIMITS(0)
       CALL  INQFNT(XMIN,XMAX,YMIN,YMAX)
       CALL  MASQU2(XMIN,XMAX,YMIN,YMAX)
       SENS=0.
       TAILLE=0.6
       JEUX=0
       EPAIS=0.1
       K=0
       CALL THICK(EPAIS)
       CALL DRAW3(0)
       X=(XMAX+XMIN)/2.
       Y=(YMAX+YMIN)/3.
       CALL DRW3TX(TAILLE,SENS,JEUX)
       CALL CTRTXT(0.,0.)
         CALL TXT2D('CENTRAGE 0 0',12,X,Y)
         CALL D8TREC(X,Y,TAILLE*12,TAILLE)
       CALL CTRTXT(1.,0.)
         CALL TXT2D('CENTRAGE 1 0',12,X,Y)
         CALL D8TREC(X-TAILLE*12,Y,TAILLE*12,TAILLE)
       CALL CTRTXT(1.,1.)
         CALL TXT2D('CENTRAGE 1 1',12,X,Y)
         CALL D8TREC(X-TAILLE*12,Y-TAILLE,TAILLE*12,TAILLE)
       CALL CTRTXT(0.,1.)
         CALL TXT2D('CENTRAGE 0 1',12,X,Y)
         CALL D8TREC(X,Y-TAILLE,TAILLE*12,TAILLE)
       CALL CTRTXT(0.,0.)
       CALL UPDATE
       CALL PPAUSE
       CALL CLEAN
       ENDIF
C-----------------------------------------------------------------------
       CALL INQCUR(IN)
       IF(IN)THEN
C        TESTE DES ENTREES
         SENS=0.
         TAILLE=0.35
         JEUX=0
         EPAIS=0.1
         CALL SETCOL(1.-R(0),1.-V(0),1.-B(0))
         CALL THICK(EPAIS)
         CALL DRW3TX(TAILLE,SENS,JEUX)
         CALL DRAW3(0)
         XMIN=-1000.
         XMAX=1000.
         YMIN=-1000.
         YMAX=2000.
         CALL MASQU2(XMIN,XMAX,YMIN,YMAX)
         CALL MASQUI(XMIN,XMAX,YMIN,YMAX)
       IF(TESTE.EQ.0.OR.TESTE.EQ.2.AND.(NTESTE.EQ.1.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST GETXY'
         CALL MASQU2(XMIN,XMAX,YMIN,YMAX)
         CALL MASQUI(XMIN,XMAX,YMIN,YMAX)
         CALL CLEAN
         CALL LIMITS(0)
         CALL TXT2D('GETXY 5 FOIS',12
     $               ,XMIN+(XMAX-XMIN)/3.,YMIN+(YMAX-YMIN)/3.)
         DO 87688 I=1,5
           CALL GETXY(X,Y)
           CALL TXT2D('X',1,X,Y)
           CALL D8CROS(X,Y,50.)
87688    CONTINUE
         CALL UPDATE
         CALL PPAUSE
         CALL CLEAN
         ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.2.AND.(NTESTE.EQ.2.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST GETXYC'
         CALL MASQU2(XMIN,XMAX,YMIN,YMAX)
         CALL MASQUI(XMIN,XMAX,YMIN,YMAX)
         CALL CLEAN
         CALL LIMITS(0)
         CALL TXT2D('GETXYC ON ARRETE SUR TOUCHE F',29
     $               ,XMIN+(XMAX-XMIN)/3.,YMIN+(YMAX-YMIN)/3.)
         BUF(1:1)='A'
87689    CONTINUE
         IF(BUF(1:1).NE.'F')THEN
           CALL GETXYC(X,Y,BUF(1:1))
           CALL TXT2D(BUF(1:1),1,X,Y)
           CALL D8CROS(X,Y,50.)
            PRINT*,'ICARAC =',ICHAR(BUF(1:1)),'  CARAC= "',BUF(1:1),'"'
           GOTO 87689
         ENDIF
         CALL UPDATE
         CALL PPAUSE
         CALL CLEAN
         ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.2.AND.(NTESTE.EQ.3.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST STROKE'
         CALL MASQU2(XMIN,XMAX,YMIN,YMAX)
         CALL MASQUI(XMIN,XMAX,YMIN,YMAX)
         CALL CLEAN
         CALL LIMITS(0)
         CALL TXT2D('STROKE',6,XMIN+(XMAX-XMIN)/3.,YMIN+(YMAX-YMIN)/3.)
         CALL STROKE(MAXXI,NBRES,XX,YY)
         WRITE(IMPR,*)'VOUS AVEZ ENTREZ:',NBRES,' POINTS'
         CALL THICK(2.)
         CALL CURVE2(XX,YY,NBRES)
         CALL THICK(EPAIS)
         CALL UPDATE
         CALL PPAUSE
         CALL CLEAN
        ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.2.AND.(NTESTE.EQ.4.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST CSTROK'
C        POUR TRAITER CORRECTEMENT DELMIN ET DELMAX, IL FAUT
C        LA MEME ECHELLE EN X ET EN Y.
         CALL MASQU2(XMIN,XMAX,XMIN,XMAX)
         CALL MASQUI(XMIN,XMAX,XMIN,XMAX)
         CALL CLEAN
         CALL LIMITS(0)
         CALL TXT2D('CSTROK',6,XMIN+(XMAX-XMIN)/3.,XMIN+(XMAX-XMIN)/3.)
         DELMIN=(XMAX-XMIN)/100.
         DELMAX=(XMAX-XMIN)/5.
         CALL MOV2TO(XMIN+(XMAX-XMIN)/10.,XMIN+(XMAX-XMIN)/10.)
         CALL LIN2OF(DELMIN,0.)
         CALL TXT2D(' DELMIN',7
     $            ,XMIN+(XMAX-XMIN)/10.+DELMIN,XMIN+(XMAX-XMIN)/10.)
         CALL MOV2TO(XMIN+(XMAX-XMIN)/10.,XMIN+(XMAX-XMIN)/5.)
         CALL LIN2OF(DELMAX,0.)
         CALL TXT2D(' DELMAX',7
     $            ,XMIN+(XMAX-XMIN)/10.+DELMAX,XMIN+(XMAX-XMIN)/5.)
         CALL CSTROK(MAXXI,NBRES,XX,YY,DELMIN,DELMAX)
         WRITE(IMPR,*)'VOUS AVEZ ENTREZ:',NBRES,' POINTS'
         CALL THICK(2.)
         CALL CURVE2(XX,YY,NBRES)
         CALL THICK(EPAIS)
         CALL UPDATE
         CALL PPAUSE
         CALL CLEAN
        ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.2.AND.(NTESTE.EQ.5.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST GETEXT'
         CALL MASQU2(XMIN,XMAX,YMIN,YMAX)
         CALL MASQUI(XMIN,XMAX,YMIN,YMAX)
         CALL CLEAN
         CALL LIMITS(0)
         CALL TXT2D('GETEXT, IL Y A UN + AU DEBUT DU TEXTE',37
     $               ,XMIN+(XMAX-XMIN)/2.,YMIN+(YMAX-YMIN)/2.)
         X=XMIN+(XMAX-XMIN)/5.
         Y=YMIN+(YMAX-YMIN)/5.
         CALL TXT2D('+',1,X,Y)
         INTEXT='TEXTE INITIAL (IL EST EDITABLE, VERIFIEZ LE!)'
         NBCIN=44
         CALL GETEXT('ENTREZ UN TEXTE:',X,Y,NBMAX,INTEXT,NBCIN )
         WRITE(IMPR,*)'NBCIN=',NBCIN
         IF(NBCIN.GT.0)THEN
           WRITE(IMPR,*)'INTEXT:"',INTEXT(1:NBCIN),'"'
         ENDIF
         CALL UPDATE
         CALL PPAUSE
         CALL CLEAN
        ENDIF
       IF(TESTE.EQ.0.OR.TESTE.EQ.2.AND.(NTESTE.EQ.6.OR.NTESTE.EQ.0))THEN
         WRITE(IMPR,*)'TEST GETNUM'
         CALL MASQU2(XMIN,XMAX,YMIN,YMAX)
         CALL MASQUI(XMIN,XMAX,YMIN,YMAX)
         CALL CLEAN
         CALL LIMITS(0)
         CALL TXT2D('GETNUM, IL Y A UN + AU DEBUT DES TEXTES',39
     $           ,XMIN+(XMAX-XMIN)/2.,YMIN+(YMAX-YMIN)/2.)
         X=XMIN+(XMAX-XMIN)/10.
         Y=YMIN+(YMAX-YMIN)/5.
         ITYP=0
         ICONT=1
         MINI=1
         INTG=7
         MAXI=10
         MINR=11.
         REEL=15.123456
         MAXR=20.
         BOOL=.FALSE.
         WRITE(IMPR,*)'L''ENTIER VALAIT:',INTG
         WRITE(BUF,'(I3.3,'' ET '',I3.3)')MINI,MAXI
         CALL TXT2D('+',1,X,Y)
         CALL GETNUM('ENTREZ UN ENTIER COMPRIS ENTRE:'//BUF(1:12)//':'
     $     ,X,Y,REEL,INTG,BOOL,ITYP,ICONT,MINI,MAXI,MINR,MAXR)
         WRITE(IMPR,*)'VOUS AVEZ ENTRER:',INTG
         WRITE(IMPR,*)'LE REEL VALAIT:',REEL
         ITYP=1
         Y=Y+(YMAX-YMIN)/5.
         WRITE(BUF,'(F5.1,'' ET '',F5.1)')MINR,MAXR
         CALL TXT2D('+',1,X,Y)
         CALL GETNUM('ENTREZ UN REEL COMPRIS ENTRE:'//BUF(1:16)//':'
     $     ,X,Y,REEL,INTG,BOOL,ITYP,ICONT,MINI,MAXI,MINR,MAXR)
         WRITE(IMPR,*)'VOUS AVEZ ENTRER:',REEL
         WRITE(IMPR,*)'LE BOOLEEN VALAIT:',BOOL
         ITYP=2
         Y=Y+(YMAX-YMIN)/5.
         CALL TXT2D('+',1,X,Y)
         CALL GETNUM('ENTREZ UN BOOLEEN:'
     $     ,X,Y,REEL,INTG,BOOL,ITYP,ICONT,MINI,MAXI,MINR,MAXR)
         WRITE(IMPR,*)'VOUS AVEZ ENTRER:',BOOL
        ENDIF
        CALL UPDATE
        CALL PPAUSE
        CALL CLEAN
       ENDIF
       GOTO 1
       END
C-----------------------------------------------------------------------
      SUBROUTINE D8CROS(X,Y,D)
      REAL X,Y,D
      CALL MOV2TO(X-D,Y)
      CALL LIN2OF(2.*D,0.)
      CALL MOV2TO(X,Y-D)
      CALL LIN2OF(0.,2.*D)
      END
C-----------------------------------------------------------------------
      SUBROUTINE D8TKAR(X,Y,DX,DY,F,TEXT,RR,VV,BB)
      REAL X,Y,DX,DY,RR,VV,BB
      LOGICAL F
C     TEXT=0 ON MET LA VALEUR DU RVB DANS LA CASE
      INTEGER TEXT
      REAL TAILLE,SENS,RR1,VV1,BB1
      REAL FXMIN,FXMAX,FYMIN,FYMAX
      REAL MXMIN,MXMAX,MYMIN,MYMAX
      INTEGER JEUX
      CHARACTER*32 BUF
      IF(F)CALL DEBFAC(0)
        CALL  MOV2TO(X,Y)
        CALL  LIN2TO(X+DX,Y)
        CALL  LIN2TO(X+DX,Y+DY)
        CALL  LIN2TO(X,Y+DY)
        CALL  LIN2TO(X,Y)
      IF(F)CALL FINFAC
      IF(TEXT.EQ.0)THEN
        CALL CTRTXT(0.5,0.5)
        WRITE(BUF,'(I3,'','',I3,'','',I3)')
     +       INT(RR*100),INT(VV*100),INT(BB*100)
        CALL  INQFNT(FXMIN,FXMAX,FYMIN,FYMAX)
        CALL  INQMSQ(MXMIN,MXMAX,MYMIN,MYMAX)
        TAILLE=(DX/(11+1))*(FXMAX-FXMIN)/(MXMAX-MXMIN)
        TAILLE=MIN(TAILLE,0.6)
        SENS=0.
        JEUX=0
        CALL DRW3TX(TAILLE,SENS,JEUX)
        CALL INQTBC(RR1,VV1,BB1,0,0)
        CALL SETCOL(1.-RR1,1.-VV1,1.-BB1)
        CALL TXT2D(BUF,11,X+DX/2.,Y+DY/2.)
        CALL CTRTXT(0.,0.)
      ENDIF
      END
C-----------------------------------------------------------------------
      SUBROUTINE D8TPRX(R,V,B,N,RR,VV,BB,RR1,VV1,BB1)
      REAL R(0:N),V(0:N),B(0:N),RR,VV,BB,RR1,VV1,BB1
      LOGICAL MODULF
      PARAMETER(MODULF=.TRUE.)
C     ATTENTION LAISSER CE PARAMETER A LA 2IEME LIGNE
      EXTERNAL IINFO
      INTEGER IINFO
C==================================================================
      INTEGER LECT,IMPR
      REAL DD,DD1,DD2,DD3
      INTEGER ICOUL,I,N
      EXTERNAL ZFNDTC
      INTEGER  ZFNDTC
      IF(.NOT.MODULF)THEN
        LECT=5
        IMPR=6
      ELSE
        IMPR=IINFO('I')
        LECT=IINFO('L')
      ENDIF
      DD=1.E+30
      IF(N.GT.2)THEN
        ICOUL= ZFNDTC(RR,VV,BB,R,V,B,N)
      ELSE
        IF(RR.EQ.R(0).AND.VV.EQ.V(0).AND.BB.EQ.B(0))THEN
          ICOUL=0
        ELSE
          ICOUL=1
        ENDIF
      ENDIF
C     DISTANCES ENTRE LES COULEUR QUE L'ON A TROUVE (ICOUL) ET CELLE
C      TROUVEE PAR LE DRIVER PERFXX (RR1,VV1,BB1) AVEC LA COULEUR DEMAND
C                (RR,VV,BB)
      DD1=SQRT((RR-R(ICOUL))**2+(VV-V(ICOUL))**2+(BB-B(ICOUL))**2)
      DD2=SQRT((RR-RR1)**2+(VV-VV1)**2+(BB-BB1)**2)
      IF(DD1.LT.DD2-0.001)THEN
        WRITE(IMPR,*)'MAUVAISE RECHERCHE DU DRIVER:'
        WRITE(IMPR,*)'     COULEUR DEMANDEE:'
     $                    ,'  R=',RR,' V=',VV, ' B=',BB
        WRITE(IMPR,*)'     COULEUR TROUVEE PAR LE DRIVER:'
     $                    ,' R=',RR1,' V=',VV1, ' B=',BB1
        WRITE(IMPR,*)'     COULEUR PLUS PROCHE:'
     $                    ,' R=',R(ICOUL),' V=',V(ICOUL), ' B=',B(ICOUL)
        WRITE(IMPR,*)' DISTANCE COULEUR DEMANDEE/COULEUR SYSTEM:',DD2
        WRITE(IMPR,*)' DISTANCE COULEUR DEMANDEE/COULEUR MEILLEURE:',DD1
       ENDIF
      END
C-----------------------------------------------------------------------
      SUBROUTINE D8TREC(X,Y,DX,DY)
      REAL X,Y,DX,DY
      CALL MOV2TO(X,Y)
      CALL LIN2OF(DX,0.)
      CALL LIN2OF(0.,DY)
      CALL LIN2OF(-DX,0.)
      CALL LIN2OF(0.,-DY)
      END
