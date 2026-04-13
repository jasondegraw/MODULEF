      subroutine PERIFE(INSTRU,v1,v2,v3,i1,i2,i3,ich,string)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C          *** TEKTRONIX 4107 EN SORTIE ***
C  INSTRU     : NUMERO DE LA FONCTION A REALISER
C  V1, V2, V3 : TABLEAUX REAL
C  I1, I2, I3 : VALEURS INTEGER
C  ICH        : TABLEAU INTEGER
C  STRING     : CHAINE CHARACTER
C ...........................................................
      save
c
      common/f3dpere/taille
      integer taille
c     noms des segments
      integer maxnoms
      parameter(maxnoms=256)
      integer noms(0:maxnoms)
      logical existnoms(maxnoms)
      integer ptnom
c
      external findnm
      integer findnm
c
      real v1(*),v2(*),v3(*)
      integer ich(*),INSTRU,i1,i2,i3
      character string*230,BUF*60,BUFFE1*10,BUFFE2*10,BUFFE3*10,
     &          BUFFE4*10,BUFFE5*10,zero*3
      integer i,j,k,nbdess,count
      integer type,colorl,colorf,jeux,intens
      integer oldtype,oldjeux
c      epaisseur  taille en u.e.
      integer epais
      integer haut(3)
      integer oldepais,oldtaille
      real sens,oldsens,dx,dy,nx,ny
      real xmin,xmax,ymin,ymax,deltax,deltay,dd1,coef,bb,rr,vv,dd
      logical fac,parien
      integer indx,nc0,nc1,nc2,nc3,nc4,nc5,icont,ixmin,iymin,ixmax,iymax
      integer ihe,ihx,ihy,numark,ilig,ifin,ir,iv,ib,ii1
c     nombre de couleurs
      integer nbcolo
      parameter(nbcolo=125)
c     table de couleur
      real r(0:nbcolo-1),v(0:nbcolo-1),b(0:nbcolo-1)
      REAL RUSINE(0:15), VUSINE(0:15), BUSINE(0:15)
      INTEGER XX,YY,IX(100),IY(100)
      CHARACTER*1 ESC,FF,GS,US
      PARAMETER(ESC=CHAR(27),FF=CHAR(12),GS=CHAR(29),US=CHAR(31))
C                 0  1  2  3  4  5  6  7  8  9 10  11 12 13 14  15
      data RUSINE/0.,1.,1.,0.,0.,0.,1.,1.,1.,.5,0.,0.,.5,1.,.33,.66/
      data VUSINE/0.,1.,0.,1.,0.,1.,0.,1.,.5,1.,1.,.5,0.,0.,.33,.66/
      data BUSINE/0.,1.,0.,0.,1.,1.,1.,0.,0.,0.,.5,1.,1.,.5,.33,.66/
      data count/0/
c
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),INSTRU
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'TEKTRONIX  4107 (entrees possibles)')
          return
c                                       { definition des parametre d'app
        elseif(instru.eq.-2)then
          ich(1)=5
          call rintg('Nombre de lignes de la zone de dialogue?'
     +       ,ich(1),1,32)
          return
c                                       { parametres par defauts ( sans
        elseif(instru.eq.-3)then
          ich(1)=5
          return
        endif
      endif
      PRINT*,'ERREUR PERIFE . INSTRUCTION INCONNU : ',INSTRU
      RETURN
1     CONTINUE
C --- INITIALISATION DU TERMINAL ------------------------ ( S.P. DEVISE)
C     I1     : NUMERO DU TERMINAL ACTIF
C     ICH(1) : Nombre de lignes de la zone de dialogue
C     VARIABLES INITIALISEES PAR DEFAUT (TYPE TRAIT, TAILLE ...)
C ---------------------------------------------------------------------
      PRINT*,'INITIALISATION PERIFE TEKTRONIX 4107'
C     4095 - 3132        ;        24 C.M.   18 CM
      if(count.eq.0)then
c        reset du terminal
        count=1
c        call writek(esc//'KV')
c        PRINT*,'INITIALISATION PERIFE TEKTRONIX 4107'
      endif
      IXMIN = 0
      IXMAX = 4095
      IYMIN = 0
      IYMAX = 3132
      COEF = ixmax/24.
      EPAIS = 1
      type = 0
      colorl=1
      fac=.false.
      taille=32
      DELTAX      = 0.
      DELTAY       = 0.
      sens=0.
      jeux=0
      oldtaille=taille
      oldsens=sens
      oldjeux=jeux
      INDX = 0
C --  INITIALISATION 4107 : MODE GRAPHIQUE (SELECT CODE)
      CALL writek(ESC//'%!'//'0' )
C --  GRAPHIQUE AIRE : FENETRE                              (SET WINDOW)
      CALL CONVXY(IXMIN,IYMIN,NC1,BUFFE1)
      CALL CONVXY(IXMAX,IYMAX,NC2,BUFFE2)
      CALL writek(ESC//'RW'//BUFFE1(1:NC1)//BUFFE2(1:NC2) )
C     GRAPHIQUE AIRE :                  (SET GRAPHICS AREA WRITING MODE)
      CALL CONVI(1,NC1,BUFFE1)
      CALL writek( ESC//'MG'//BUFFE1(1:NC1) )
C --  DIALOGUE AIRE (NOMBRE DE LIGNES)           (SET DIALOG AREA LINES)
      ILIG = ICH(1)
      CALL CONVI(ILIG,NC1,BUFFE1)
      CALL writek( ESC//'LL'//BUFFE1(1:NC1) )
C     DIALOGUE AIRE VISIBILITE              (SET DIALOG AREA VISIBILITY)
      CALL writek( ESC//'LV1')
C     DIALOGUE AIRE ECRITURE              (SET DIALOG AREA WRITING MODE)
      CALL CONVI(0,NC1,BUFFE1)
      CALL writek( ESC//'LM'//BUFFE1(1:NC1) )
C --  CLEAN PAGE ALPHANUMERIQUE                    (CLEAN AIRE DIALOGUE)
      CALL writek(ESC//'LZ' )
C     CLEAN PAGE GRAPHIQUE                        (CLEAN AIRE GRAPHIQUE)
      CALL writek(ESC//FF)
C     VIDER BUFFER                                        (VIDER BUFFER)
      CALL writek(' ')
C --  COULEUR : INITIALISATION DE LA TABLE DES COULEURS ( 0 --> 15 )
      DO 1000 I = 0,15
        RR = MIN( 100. , MAX(0.,RUSINE(I)*100.) )
        VV = MIN( 100. , MAX(0.,VUSINE(I)*100.) )
        BB = MIN( 100. , MAX(0.,BUSINE(I)*100.) )
        CALL CONVI( 1        ,NC1,BUFFE1)
        CALL CONVI( I        ,NC2,BUFFE2)
        CALL CONVI( NINT(RR) ,NC3,BUFFE3)
        CALL CONVI( NINT(VV) ,NC4,BUFFE4)
        CALL CONVI( NINT(BB) ,NC5,BUFFE5)
C
        CALL writek( ESC//'TG'//BUFFE1(1:NC1)//'4'//BUFFE2(1:NC2)//
     &              BUFFE3(1:NC3)//BUFFE4(1:NC4)//BUFFE5(1:NC5) )
C
1000  CONTINUE
C     R-V-B DES PATTERN
      DO 1003 IB = 0 , 4
        DO 1002 IV = 0 , 4
          DO 1001 IR = 0 , 4
            R(IB+5*IV+25*IR) = IR / 4.
            V(IB+5*IV+25*IR) = IV / 4.
            B(IB+5*IV+25*IR) = IB / 4.
 1001     CONTINUE
 1002   CONTINUE
 1003 CONTINUE
C     COULEUR GRAPHIQUE AIRE : SELECTIONNER LE MODE : ROUGE-VERT-BLEU
      CALL writek(ESC//'TM130')
C     COULEUR CARACTERE,CURSEUR,FOND DIALOGUE    (SET DIALOG AREA INDEX)
      CALL CONVI( 1,NC1,BUFFE1)
      CALL CONVI( 0,NC2,BUFFE2)
      CALL CONVI( 0,NC3,BUFFE3)
      CALL writek(ESC//'LI'//BUFFE1(1:NC1)//BUFFE2(1:NC2)
     $         //BUFFE3(1:NC3))
C     COULEUR CURSEUR (HUE=50 ; LIGTNESS=75 ; SATURATION=100)
      CALL CONVI( 50,NC1,BUFFE1)
      CALL CONVI( 75,NC2,BUFFE2)
      CALL CONVI(100,NC3,BUFFE3)
      CALL writek(ESC//'TC'//BUFFE1(1:NC1)//BUFFE2(1:NC2)
     $           //BUFFE3(1:NC3))
C --  CARACTERE : ORIENTATION                   (SET GRAPHTEXT ROTATION)
      CALL CONVR(SENS,NC1,BUFFE1)
      CALL writek( ESC//'MR'//BUFFE1(1:NC1)//'0' )
C     CARACTERES VERTICAUX
      CALL writek(ESC//'MA01' )
C     CARACTERE : POLICE (2:HARD STROKE; 1:HARD STRING; -1, -2, -3:SOFT)
      CALL CONVI( 2,NC1,BUFFE1)
      CALL writek( ESC//'MQ'//BUFFE1(1:NC1))
C     CARACTERE : TAILLE (SET GRAPHTEXT SIZE 32<TAILLE<126)
      CALL CONVI(TAILLE,NC1,BUFFE1)
      CALL writek( ESC//'MC'//BUFFE1(1:NC1) )
C     CARACTERE : COULEUR 1                             (SET TEXT INDEX)
      CALL writek( ESC//'MT1')
C --  LIGNE : COULEUR ;                                 (SET LINE INDEX)
      CALL CONVI(COLORL,NC1,BUFFE1)
      CALL writek( ESC//'ML'//BUFFE1(1:NC1) )
      CALL writek( ESC//'MT'//BUFFE1(1:NC1) )
C     FACETTE                                     (SELECT FILLPATTERN)
      COLORF = colorl
      CALL CONVI(COLORF+50,NC1,BUFFE1)
c                                                               { select
c
      CALL writek(ESC//'MP'//BUFFE1(1:NC1))
C     LIGNE : TYPE DE TRAIT (PLEIN) ;                   (SET LINE STYLE)
      CALL CONVI(TYPE,NC1,BUFFE1)
      CALL writek( ESC//'MV'//BUFFE1(1:1) )
c     controle de flux        in/out
      call writek(esc //'NF3')
c      zero
       call convi(0,nc0,zero)
c      pivot
       CALL CONVXY(0,0,NC1,BUFFE1)
c                                                          { set pivot p
c
       call writek(esc//'SP'//buffe1(1:nc1))
c     init des noms
      DO 87655 PTNOM=1,MAXNOMS
        existnoms(ptnom)=.false.
87655 CONTINUE
      noms(0)=0
c     teste si il existe encore des segments de memorises dans le termin
c      si oui on les detruits
      call convi(32767,nc2,buffe2)
c                                                              { detruit
c
      call writek(esc//'SK'//buffe2(1:nc2))
      call convi(-1,nc1,buffe1)
c                                             {nombre de caracteres de l
c
      call convi(1,nc2,buffe2)
      call writek(esc//'SQ'//buffe1(1:nc1)//buffe2(1:nc2)//'V')
987   continue
      buffe1(1:7)=' '
      read(*,'(a7)',err=988,end=988)buffe1(1:7)
c      print*,'on a recuperer:',(ichar(buffe1(i:i)),i=1,7)
c     teste si derniere ligne ( que des blancs )
      DO 87656 I=1,7
        if(buffe1(i:i).ne.' ')then
c         ce n'est pas la derniere
          k=1
c                                         { suprime les blancs en tete }
c
          DO 87657 J=1,3
            if(buffe1(j:j).eq.' ')k=j+1
87657     CONTINUE
          print*,'a l''initialisation on detruit le segment'''
     $          ,buffe1(k:3),'''',(ichar(buffe1(j:j)),j=k,3)
c                                                                 { on l
c
          call writek(esc//'SK'//buffe1(k:3))
c         suivant
          goto 987
        endif
87656 CONTINUE
      return
988   continue
      print*,'err ou end'
      RETURN
2     continue
C --- DEFINITIONS DES CARACTERISTIQUES GRAPHIQUES ---------(S.P. LIGH3)
C     IN : I1 : INTENSITE
c          i2= si stereo ( droite=4  / gauche=2 )
C          I3 : NUMERO DE LA COULEUR DANS LA TABLE DES COULEURS
C          ( SI <0 ON NE LES PREND PAS EN COMPTE )
C ---------------------------------------------------------------------
      if(i1.ge.0)then
        intens=i1
      endif
      IF(I3.GE.0 .AND. I3.LE.NBCOLO-1)THEN
C       LIGNE :                                         (SET LINE INDEX)
        DD=1.E+30
        DO 2000 I=0,15
          DD1=max(abs(R(I3)-RUSINE(I))
     +           ,abs(V(I3)-VUSINE(I))
     +           ,abs(B(I3)-BUSINE(I)) )
          IF(DD1.LT.DD)THEN
            COLORL=I
            DD=DD1
          ENDIF
2000    CONTINUE
        CALL CONVI(COLORL,NC1,BUFFE1)
c                                                               {set lin
c
        CALL writek( ESC//'ML'//BUFFE1(1:NC1) )
c                                                               {set tex
c
        CALL writek( ESC//'MT'//BUFFE1(1:NC1) )
C       FACETTE                                     (SELECT FILLPATTERN)
        COLORF = I3
        CALL CONVI(COLORF+50,NC1,BUFFE1)
c                                                               { select
c
        CALL writek(ESC//'MP'//BUFFE1(1:NC1))
      ENDIF
      return
c
3     continue
C --- DEFINITIONS DES TRAITS (TYPE TRACE DES LIGNE)---(S.P. DRAW3,THICK)
C     IN : I1    : TYPE DES TRAITS (PLEINS, POINTILLES,TIRETE,AUTRE)
C          V1(1) : EPAISSEUR DU TRAIT EN MM.
C          ( SI I1<0 ON NE TRACE PAS LA LIGNE OU LE TEXTE, TYPE = I1 )
C          ( SI V1(1)<0 ON NE LE PREND PAS EN COMPTE)
C ---------------------------------------------------------------------
      if(i1.ne.type) then
C       LIGNE :                                           (SET LINE STYL
        TYPE = min(i1,7)
        if(type.ge.0)then
          CALL CONVI(TYPE,NC1,BUFFE1)
c                                                             {set line
c
          CALL writek( ESC//'MV'//BUFFE1(1:1) )
        endif
      endif
      IF(V1(1).GE.0. .AND. V1(1).NE.EPAIS) THEN
        EPAIS = MAX(1,INT(V1(1)/10.*COEF))
      ENDIF
      return
c
4     continue
C --- TRACE D'UN SEGMENT DE DROITE -----------------------(S.P. LIN2TO)
C     IN : V1(1),V1(2) : ABSCISSE ET ORDONNEE DEBUT SEGMENT EN C.M.
C          V2(1),V2(2) : ABSCISSE ET ORDONNEE FIN   SEGMENT EN C.M.
C          ( SI TYPE < 0 ON NE TRACE PAS LE SEGMENT )
C ---------------------------------------------------------------------
      IF(TYPE .LT. 0) RETURN
      parien = .true.
      if(fac)then
        if(indx.eq.0)then
           indx=indx+1
           IX(indx)=MAX(MIN(float(ixmax),V1(1)*COEF),0.)
           IY(indx)=MAX(MIN(3131.,V1(2)*COEF),0.)
        endif
        indx=indx+1
        IX(indx)=MAX(MIN(float(ixmax),V2(1)*COEF),0.)
        IY(indx)=MAX(MIN(float(iymax-1),V2(2)*COEF),0.)
      else
C       TRACE DU TRAIT
        IX(1)=MAX(MIN(float(ixmax),V1(1)*COEF),0.)
        IY(1)=MAX(MIN(float(iymax-1),V1(2)*COEF),0.)
        IX(2)=MAX(MIN(float(ixmax),V2(1)*COEF),0.)
        IY(2)=MAX(MIN(float(iymax-1),V2(2)*COEF),0.)
        CALL TKLIgn(IX,IY,EPAIS)
      endif
      RETURN
c
5     continue
C --- TRACE D'UN TEXTE -------------------------------------(S.P. TXT2D)
C     IN :I1     : NOMBRE DE CARACTERES DU TEXTE
C         V1(1),V1(2)  : ABSCISSE ET ORDONNEE DU DEBUT DU TEXTE
C         STRING :LE TEXTE
C         (SI TYPE <0 PAS DE TRACE)
C         (SI I1 = 1 ET STRING(1:1)=+,*,O,..., CENTRAGE DU TEXTE)
C ----------------------------------------------------------------------
      if(type.lt.0)return
      parien = .true.
C     TEXTE DANS L'AIRE GRAPHIQUE                   (DISABLE DIALOG AREA
      CALL CONVI(0,NC1,BUFFE1)
      CALL writek( ESC//'KA'//BUFFE1(1:NC1)//US )
      XX=V1(1)*COEF
      YY=V1(2)*COEF
      if(i1.eq.1.and.(
     +        string(1:1).eq.'+'
     +    .or.string(1:1).eq.'*'
     +    .or.string(1:1).eq.'0'
     +    .or.string(1:1).eq.'O'
     +    .or.string(1:1).eq.'o'
     +    .or.string(1:1).eq.'x'
     +    .or.string(1:1).eq.'X'
     +    .or.string(1:1).eq.'.'
     +   ))then
c       cas d'UN caractere centre
        if(string(1:1).eq.'+')then
          numark=2
        elseif(string(1:1).eq.'*')then
          numark=3
        elseif(string(1:1).eq.'0')then
          numark=8
        elseif(string(1:1).eq.'O')then
          numark=4
        elseif(string(1:1).eq.'o')then
          numark=6
        elseif(string(1:1).eq.'x')then
          numark=9
        elseif(string(1:1).eq.'X')then
          numark=5
        elseif(string(1:1).eq.'.')then
          numark=0
        endif
        call convi(numark,nc1,buffe1)
c                                                             { set mark
c
        call writek(esc//'MM'//buffe1(1:nc1))
c       draw marker
        call convxy(xx,yy,nc1,buffe1)
c                                                            { draw mark
c
        call writek(esc//'LH'//buffe1(1:nc1))
      else
c        centrage :deplacement normal
        nx=-sin(sens)*taille*deltay
        ny= cos(sens)*taille*deltay
c        centrage : deplacement longitudinal
        dx=cos(sens)*i1*taille*deltax
        dy=sin(sens)*i1*taille*deltax
        xx=xx-dx-nx
        yy=yy-dy-ny
        XX=MAX(MIN(ixmax,XX),0)
        YY=MAX(MIN(iymax-1,YY),0)
C --    POSITIONNEMENT DU TEXTE : DEPLACEMENT VERS LE POINT XX , YY
        CALL CONVXY(XX,YY,NC1,BUFFE1)
c                                                                 { move
c
        CALL writek( ESC//'LF'//BUFFE1(1:NC1)//US )
C --    HARD
        II1 = MIN(230,I1)
        CALL CONVI(II1,NC1,BUFFE1)
c
c
        CALL writek( ESC//'LT'//BUFFE1(1:NC1)//STRING(1:II1) )
      endif
C     CARACTERE                                    (ENABLE DIALOG AREA)
      CALL CONVI(1,NC1,BUFFE1)
      CALL writek( ESC//'KA'//BUFFE1(1:NC1) )
      RETURN
6     continue
C --- DEBUT AS D'UNE ZONE DESIGNABLE -----------------------S.P. DEBAS)
C     IN : I1 : IDENTIFICATEUR DE LA ZONE
C --------------------------------------------------------------------
      return
7     continue
C --- FIN AS D'UNE ZONE DESIGNABLE ------------------------(S.P. FINAS)
C     IN : I1 : IDENTIFICATEUR DE LA ZONE
C --------------------------------------------------------------------
      return
8     continue
C --- CARACTERISTIQUE DE TRACE DU TEXTE ------------------(S.P. DRW3TX)
C     IN : V1(1)=TAILLE DU TEXTE EN CENTIMETRES
C          V2(1)=SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C          I1=JEUX (POLICE)
C --------------------------------------------------------------------
      IF(V1(1).LT.0)RETURN
C     IHY, IHX, IHE: HAUTEUR, LARGEUR, ESPACEMENT DES CARACTERES EN U.E
      ihy=V1(1)*COEF
      taille=ihy
      IHX = ihy*0.8
      IHE = ihy*0.2
      CALL CONVI(IHX,NC1,BUFFE1)
      CALL CONVI(IHY,NC2,BUFFE2)
      CALL CONVI(IHE,NC3,BUFFE3)
      CALL writek(ESC//'MC'//BUFFE1(1:NC1)//BUFFE2(1:NC2)
     $         //BUFFE3(1:NC3))
      sens=v2(1)*90.
      CALL CONVR(SENS,NC1,BUFFE1)
      CALL writek( ESC//'MR'//BUFFE1(1:NC1)//zero(1:nc0) )
C 2:HARD STROKE; 1:HARD STRING; 0:PRINT*; -1:SOFT 1; -2:SOFT 2; -3:SOFT
      jeux=i1
      IF (JEUX .EQ. 1 .OR. JEUX .EQ. 2) THEN
        CALL CONVI(jeux,NC1,BUFFE1)
        CALL writek( ESC//'MQ'//BUFFE1(1:NC1) )
      END IF
      RETURN
c
9     continue
C --- DEBUT D'UNE FACETTE (BEGINPANEL) -------------------(S.P. DEBFAC)
C     IN : I1=0 CONTOUR EXTERIEURE, I1=1 INTERIEURE(TROU)
C          DEBFAC(0)
C            ...
C          DEBFAC(1)
C            ...
C          DEBFAC(1)
C            ...
C          FINFAC
C --------------------------------------------------------------------
      fac=.true.
      indx=0
      ICONT = I1
      RETURN
c
10    continue
C --- FIN DE FACETTE  (ENDPANEL) -------------------------(S.P. FINFAC)
C     FIN DE FACETTE  ON  TRACE UNE FACETTE DE INDX SOMMETS
C     IL FAUT FAIRE A SA FERMETURE
C --------------------------------------------------------------------
        CALL CONVI(0,NC1,BUFFE1)
c                                                                  { lig
c
        CALL writek( ESC//'MV'//BUFFE1(1:NC1) )
      CALL CONVXY(IX(1),IY(1),NC1,BUFFE1)
      IF(ICONT .EQ. 0) THEN
        BUFFE2(1:1) = '1'
      ELSE
        BUFFE2(1:1) = '0'
      ENDIF
c                                                                      {
c
      CALL writek(ESC//'LP'//BUFFE1(1:NC1)//BUFFE2(1:1))
      if(ix(indx).eq.ix(1).and.iy(indx).eq.iy(1))then
        ifin=indx-1
      else
        ifin=indx
      endif
      DO 4000 I = 2 , IFIN
        CALL CONVXY(IX(I),IY(I),NC1,BUFFE1)
c                                                             { draw }
c
        CALL writek( ESC//'LG'//BUFFE1(1:NC1))
 4000 CONTINUE
c                                                       { endpanel }
c
      CALL writek(ESC//'LE')
      FAC = .FALSE.
      indx=0
      CALL CONVI(TYPE,NC1,BUFFE1)
c                                                                    { l
c
      CALL writek( ESC//'MV'//BUFFE1(1:1) )
      return
c
11    continue
C --- CLEAN DE L'ECRAN (ON IMPRIME) -----------------------(S.P. CLEAN)
      if(parien) then
        nbdess = nbdess + 1
        CALL writek( ESC // FF)
      endif
      parien = .false.
c     l'affichage de tous les segments visibles est fait par le terminal
      return
12    continue
C --- AFFICHAGE D'UN SEGMENT ----------------------(S.P. DSPLAY,HIGHLT)
C     IN : I1 = 0 (AFFICHAGE NORMAL) ; I1 = 1 (CLIGNOTEMENT)
C          ICH(1) = NUMERO DU SEGMENT
C --------------------------------------------------------------------
c      if(i1.eq.0)then
c        print*,'DSPLAY(',ich(1),')'
c      else
c        print*,'HIGHLT(',ich(1),',1)'
c      endif
      i=findnm(noms,existnoms,maxnoms,ich(1))
      if(i.gt.0)then
c        print*,'       on affiche le segment',noms(i)
        call convi(noms(i),nc1,buffe1)
        if(i1.eq.0)then
c         set segment highlighting off
          call writek(esc//'SH'//buffe1(1:nc1)//'0')
c         set segment visibility on
          call writek(esc//'SV'//buffe1(1:nc1)//'1')
        else
c          print*,'set segment highlighting on'
          call writek(esc//'SH'//buffe1(1:nc1)//'1')
        endif
      elseif(i.lt.0)then
c        print*,'       demande d''affichage d''un segment inexistant:'
c     $          ,noms(abs(i))
        existnoms(abs(i))=.false.
      endif
      return
13    continue
C --- OUVERTURE D'UN SEGMENT ------------------------------(S.P. OPENG)
C     IN : ICH(1) = NUMERO DU SEGMENT (ICH(1),ICH(2),ICH(3))
C         (UN SEGMENT REPRESENTE 1 SEQUENCE D'INSTRUCTIONS GRAPHIQUES,
C          DEFINIE ENTRE OPENG ET CLOSEG)
C --------------------------------------------------------------------
c      print*,'OPENG(',ich(1),')'
      ptnom=findnm(noms,existnoms,maxnoms,ich(1))
      call convi(noms(abs(ptnom)),nc1,buffe1)
      if(ptnom.gt.0)then
c        print*,'       on re-ouvre le segment',noms(ptnom)
c        print*,'on eteint',noms(ptnom)
c                                                                  { on
c
c        call writek(esc//'SV'//buffe1(1:nc1)//'0')
            call convi(32767,nc2,buffe2)
c        print*,'on detruit 32767'
c                                                                    { d
c
            call writek(esc//'SK'//buffe2(1:nc2))
c        print*,'on  renome',noms(ptnom),' en 32767'
c
            call writek(esc//'SR'//buffe1(1:nc1)//buffe2(1:nc2))
c        print*,'on detruit',noms(ptnom)
c                                                                    { d
c
            call writek(esc//'SK'//buffe1(1:nc1))
c        print*,'on ouvre',noms(ptnom)
c                                                                   { op
c
            call writek(esc//'SO'//buffe1(1:nc1))
c        print*,'on include 32767 dans',noms(ptnom)
c                                                                   { in
c
            call writek(esc//'LK'//buffe2(1:nc2))
c        print*,'on detruit 32767'
c                                                                    { d
c
            call writek(esc//'SK'//buffe2(1:nc2))
      elseif(ptnom.lt.0)then
c        print*,'       on ouvre le segment',noms(abs(ptnom))
c                                                                 { open
c
        call writek(esc//'SO'//buffe1(1:nc1))
        CALL CONVI(COLORL,NC1,BUFFE1)
c                                                                 {set l
c
        CALL writek( ESC//'ML'//BUFFE1(1:NC1) )
c                                                                 {set t
c
        CALL writek( ESC//'MT'//BUFFE1(1:NC1) )
        CALL CONVI(COLORF+50,NC1,BUFFE1)
c                                                                 { sele
c
        CALL writek(ESC//'MP'//BUFFE1(1:NC1))
        if(type.ge.0)then
          CALL CONVI(TYPE,NC1,BUFFE1)
c                                                                 {set l
c
          CALL writek( ESC//'MV'//BUFFE1(1:1) )
        endif
        CALL CONVI(IHX,NC1,BUFFE1)
        CALL CONVI(IHY,NC2,BUFFE2)
        CALL CONVI(IHE,NC3,BUFFE3)
c
c
        CALL writek(ESC//'MC'//BUFFE1(1:NC1)//BUFFE2(1:NC2)
     $         //BUFFE3(1:NC3))
        CALL CONVI(nint(SENS),NC1,BUFFE1)
c
c
        CALL writek( ESC//'MR'//BUFFE1(1:NC1)//zero(1:nc0) )
        IF (JEUX .EQ. 1 .OR. JEUX .EQ. 2) THEN
          CALL CONVI(jeux,NC1,BUFFE1)
c
c
          CALL writek( ESC//'MQ'//BUFFE1(1:NC1) )
        END IF
      endif
      return
14    continue
C --- FERMETURE D'UN SEGMENT -----------------------------(S.P. CLOSEG)
c      print*,'CLOSEG du segment',noms(abs(ptnom))
      call writek(esc//'SC')
      return
15    continue
C --- DESTRUCTION D'UN SEGMENT -----------------------------(S.P. KILL)
C     IN ICH(1) : NUMERO DU SEGMENT
C ---------------------------------------------------------------------
c      print*,'KILL(',ich(1),')'
      i=findnm(noms,existnoms,maxnoms,ich(1))
      if(i.gt.0)then
c        print*,'       on detruit le segment',noms(i)
        call convi(noms(i),nc1,buffe1)
c                                                                 { on l
c
        call writek(esc//'SK'//buffe1(1:nc1))
        existnoms(i)=.false.
      elseif(i.lt.0)then
c        print*,'       demande de destruction d''un segment inexistant:
c     $        ,noms(abs(i))
        existnoms(abs(i))=.false.
      endif
      return
16    continue
C --- EFFACEMENT D'UN SEGMENT ----------------------------(S.P. REMOVG)
C     IN ICH(1) : NUMERO DU SEGMENT
C ---------------------------------------------------------------------
c      print*,'REMOVG(',ich(1),')'
      i=findnm(noms,existnoms,maxnoms,ich(1))
      if(i.gt.0)then
c        print*,'       on efface le segment',noms(i)
        call convi(noms(i),nc1,buffe1)
c         set segment visibility off
c                                                                 { on l
c
        call writek(esc//'SV'//buffe1(1:nc1)//'0')
      elseif(i.lt.0)then
c        print*,'       demande l''effacement d''un segment inexistant:'
c     $        ,noms(abs(i))
        existnoms(abs(i))=.false.
      endif
      return
17    continue
C --- DEMANDE DE LA TAILLE DE L'ECRAN --------------------(S.P. SZSCRN)
C     OUT : V1(1:4)
C     RENVOIE LA TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
C ------------------------------------------------ --------------------
      XMIN  = 0.
      XMAX  = 24.
      YMIN  = 0.
      YMAX  = (iymax-1) /coef
      v1(1) = XMIN
      v1(2) = XMAX
      v1(3) = YMIN
      v1(4) = YMAX
      return
c
18    continue
C --- TEST D'EXISTENCE D'UN SEGMENT ---------------------(S.P. INQEXS)
C     IN : ICH(1)=NUMERO DU SEGMENT
C     OUT : I2 = 0 SI NOM EXISTE
C            #0 SI NOM N'EXISTE PAS
C -------------------------------------------------------------------
c        print*,'INQEXS(',ich(1),',',i2,')'
        i=findnm(noms,existnoms,maxnoms,ich(1))
        if(i.gt.0)then
          i2=0
c          print*,'Le segment',noms(i),' existe'
        else
          i2=1
c          print*,'Le segment',noms(abs(i)),' n''existe pas'
        endif
      return
c
19    continue
C --- LISTE DES SEGMENTS EXISTENTS -----------------------(S.P. INQNXS)
C    IN : I1 = 1 INITIALISATION DE LA RECHERCHE DES NOMS
C         I1 = 0 DEMANDE LE NUMERO DU SEGMENT SUIVANT
C    OUT: (SI I1=0) I2 = 0 (ICH(1)= NOM DU SUIVANT),
C                  I2 = 1 (IL N'Y A PLUS DE CLE)
C --------------------------------------------------------------------
c        print*,'INQNXS(',ich(1),',',i1,')'
        if(i1.eq.1)then
c          print*,'Initialisation de la recherche'
          i=0
        else
c         nom suivant
1901      continue
          i=i+1
          if(i.le.maxnoms)then
            if(existnoms(i))then
              i2=0
              ich(1)=noms(i)
            else
              goto 1901
            endif
          else
            i2=1
          endif
        endif
      return
20    continue
C --- MISE A JOUR DE L'ECRAN -----------------------------(S.P. UPDATE)
C     UPDATE DES MODIFICATIONS , ON MET L'ECRAN A JOUR
C --------------------------------------------------------------------
c      print*,'perife:UPDATE des modifications'
      return
c
21    continue
C --- FERMETURE DU PERIPHERIQUE --------------------------(S.P. ENDDEV)
C     IN : I1 : NUMERO DU DEVICE
C ---------------------------------------------------------------------
c     effacement de tous les segments
      call convi(32767,nc1,buffe1)
c                                                              { detruit
c
      call writek(esc//'SK'//buffe1(1:nc1))
      DO 87658 PTNOM=1,MAXNOMS
        if(existnoms(ptnom))then
        call convi(noms(ptnom),nc1,buffe1)
c                                                                 { on l
c
        call writek(esc//'SV'//buffe1(1:nc1)//'0')
c                                                                 { on l
c
        call writek(esc//'SK'//buffe1(1:nc1))
        endif
87658 CONTINUE
      CALL writek( ESC // FF)
      CALL writek( ESC // 'KC')
      CALL CONVI(32,NC1,BUFFE1)
      CALL writek( ESC//'LL'//BUFFE1(1:NC1) )
      if(parien) then
        nbdess = nbdess + 1
        parien = .false.
      endif
      return
c
22    continue
C --- PASSAGE EN MODE STEREO -----------------------------(S.P. STEREO)
C     IN : I1=1 (OUI) ; I1=0 (NON)
C     OUT: I2=0 OK ON FAIT LA STEREO
C          I2#0 ON NE PEUT PAS FAIRE
C --------------------------------------------------------------------
      i2=-1
      return
23    continue
C --- COULEUR COURANTE -----------------------------------(S.P. INQCOL)
C     OUT : V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
C ---------------------------------------------------------------------
       v1(1)=r(colorf)
       v2(1)=v(colorf)
       v3(1)=b(colorf)
       return
24    continue
C --- FORCER LA COULEUR COURANTE -------------------------(S.P. SETCOL)
C     IN : V1(1),V2(1),V3(1)
C          FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
C ---------------------------------------------------------------------
C     LIGNE                                            (SET LINE INDEX)
        DD=1.E+30
        DO 3000 I=0,15
          DD1=max(abs(V1(1)-RUSINE(I)),abs(V2(1)-VUSINE(I)),
     &            abs(V3(1)-BUSINE(I)))
          IF(DD1.LT.DD)THEN
            COLORL=I
            DD=DD1
          ENDIF
3000    CONTINUE
        CALL CONVI(COLORL,NC1,BUFFE1)
        CALL writek( ESC//'ML'//BUFFE1(1:NC1)//US )
        CALL writek( ESC//'MT'//BUFFE1(1:NC1)//US )
C     FACETTE                                     (SELECT FILLPATTERN)
        DD=1.E+30
        DO 3001 I=0,NBCOLO-1
          DD1=max(abs(V1(1)-R(I)),abs(V2(1)-V(I)),abs(V3(1)-B(I)))
          IF(DD1.LT.DD)THEN
            COLORF = I
            DD     = DD1
          ENDIF
3001    CONTINUE
        CALL CONVI(COLORF+50,NC1,BUFFE1)
        CALL writek(ESC//'MP'//BUFFE1(1:NC1))
      CALL writek(US)
      return
25    continue
C --- NOMBRE DE COULEURS ---------------------------------(S.P. INBCOL)
C     OUT : I1=NOMBRE DE COULEURS POSSIBLES (>=2)
C --------------------------------------------------------------------
       i1=nbcolo
      return
26    continue
C --- DEFINIR UNE TABLE DE COULEURS ----------------------(S.P. SETTBC)
C     SETTBC: IN:
C              V1(1:),V2(1:),V3(1:),I1,I2
C             OUT:
C              I3
C             FORCE V1(1:),V2(1:),V3(1:) [0..1] DANS LA TABLE DE COULEUR
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3#0
C --------------------------------------------------------------------
C      PRINT*,'PE4107 TABLE DE COULEUR NON MODIFIABLE'
      I3=-1
      RETURN
27    CONTINUE
C --- NOMBRE DE COULEURS ET TABLE ------------------------(S.P. INQTBC)
C     INQTBC: IN:
C               I1,I2
C             OUT
C               V1(1:),V2(1:),V3(1:)
C             RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2
C             INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             ON RENVOIE I2-I1+1 VALEURS
C             REMARQUE: POUR I1=0 ON A LA COULEUR DU FOND
C ---------------------------------------------------------------------
       J=0
       DO 2701 I=MAX(MIN(I1,I2),0),MIN(MAX(I2,I1),NBCOLO-1)
         J=J+1
         V1(J)=R(I)
         V2(J)=V(I)
         V3(J)=B(I)
2701   CONTINUE
      RETURN
28    CONTINUE
C --- CLIP HARD SUR LE RECTANGLE DEFINI PAR V1(1:4) ----------(S.P. ????
C     IN : V1(1:4) = XMIN,XMAX,YMIN,YMAX EN C.M.
C          I1 = 1 => CLIP
C          I1 = 0 => PAS DE CLIP
C --------------------------------------------------------------------
      return
29    continue
C --- EFFACEMENT SELECTIF --------------------------------(S.P. INQFAC)
C     OUT : I1 = 0 SI EFFACEMENT SELECTIF POSSIBLE , I1 # 1 SINON
C               ( C.A.D. SI PRIORITEE TEMPORELLE POUR LE FILLING)
C ---------------------------------------------------------------------
      I1 = 0
      return
30    continue
C --- EXISTENCE D'ENTREE ---------------------------------(S.P. INQCUR)
C     OUT: I1 = 0 SI EXISTE DES ENTREES AU CURSEUR ASSOCIES A CE DEVICE,
C          I1 = 1 SINON
C          SI DES ENTREES EXISTENT ON GARDERA LE MEME NUMERO DE TERMINAL
C          DEVICE(N)-> DEVICI(N) (CF. ITRCTG, POUR TERMINAL EN ENTREE)
C ---------------------------------------------------------------------
      I1 = 0
      return
31    continue
C --- QUALITE MAXIMALE DES TEXTES ------------------------(S.P. INQMQT)
C     OUT : I1 = 0 SI QUALITEE MAX DU TEXT EST HARD_WARE
C           (LE TEXT SOFT EST PLUS MAUVAIS QUE LE HARD )
C           I1 = 1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
C           (LE TEXT HARD EST PLUS MAUVAIS QUE LE SOFT )
C ---------------------------------------------------------------------
      I1 = 1
      return
32    continue
C --- CENTRAGE DU TEXTE ----------------------------------(S.P. CTRTXT)
C     IN : V1(1) = DELTAX POSITION DANS UNE BOITE (0.,0.) (1.,1.)
C          V1(2) = DELTAY  POSITION DU CENTRE DU TEXTE A ECRIRE EN X, Y
C          (X=DELTAX , Y=DELTAY). PAR DEFAUT DELTAX = 0. , DELTAY = 0.
c      deltay=1 --->
c      deltay=0 --->TEXTE
c                   ^   ^
c                   |   |
c        deltax=0 - -   |-  deltax=1
C ---------------------------------------------------------------------
      deltax = v1(1)
      deltay = v1(2)
      return
33    continue
c      inquire du nombre maxi de segments geres---------- ( S.P. INQSGM)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement TOUTES les instr
c                                                       ======
c                   12   dsplay highlt
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
       i1=maxnoms
      return
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=colorf
      return
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 )
      PRINT*,'PAS DE HARD-COPY POUR PERIFE!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      end
