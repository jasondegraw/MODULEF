C     SPECTRUM (VERSATEC COULEUR AVEC SOFT VERSAPLOT)
      SUBROUTINE PERIFB(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
      SAVE
C
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(*),ICODOP,I1,I2,I3,I,MARK,NC,I3OLD
      CHARACTER *(*)STRING
      INTEGER NBCOLO
      INTEGER IERR,COLOR,TYPE,INDX,NBPLOT,count,j
      REAL R(0:256),V(0:256),B(0:256),RR,VV,BB,X(256),Y(256)
      REAL D,D1,EPAIS,TAILLE,SENS,DELTAX,DELTAY,nx,ny,dx,dy
      real xx,yy,pi
      LOGICAL FACE,PARIEN
C-----  PARIEN  DIT SI LE DESSIN EST NO VIDE (.TRUE.) OU VIDE (.FALSE.)
      logical stereo
c          rouge et vert pour la stereo qui est en rouge et cyan....
      INTEGER ROUGE,VERT
      PARAMETER(ROUGE=4,VERT=2)
      include 'spectrum_rvb.ins'
      DATA R(  0)/1.00000/,V(  0)/1.00000/,B(  0)/1.00000/
      DATA PARIEN/.FALSE./
C
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
      if(icodop.lt.0)then
        if(    icodop.eq.-1)then
          call wchari(i1,'VERSATEK(SPECTRUM avec logiciel VERSAPLOT)')
          return
        elseif(icodop.eq.-2)then
          return
        elseif(icodop.eq.-3)then
          return
        endif
      endif
      PRINT*,'ERREUR PERIFB SPECTRUM. CODOP INCONNU',ICODOP
      RETURN
1     CONTINUE
      PRINT*,'BIEN VENUE A BORD DU SPECTRUM (VERSATEC COULEUR)'
      CALL VPOPT(101,0,0.0,IERR)
      pi=3.141592653
        CALL PLOTS(0,0,0)
        COUNT=1
      CALL CUT(-1)
      PARIEN = .FALSE.
      NBPLOT = 0
C     POUR TRAVAILLER AVEC DES COORDONNEES EN C.M.
      CALL FACTOR(1./2.54)
      CALL TONFLG(0)
C     TRACE CONTINUE
      TYPE=0
C     EPAISSEUR EN NOMBRE DE TRAITS
      EPAIS=0.
C     PAS DE FILLING
      FACE=.FALSE.
C     COULEUR NOIR
      COLOR=1
C     TAILLE EN C.M.
      TAILLE=0.6
C     SENS HORIZONTAL EN DEGRES
      SENS=0.
      DELTAX = 0
      DELTAY = 0
      CALL NEWPEN(INT(EPAIS))
      CALL PENCLR(INT(EPAIS),MOD(COLOR-1,8)+1)
C     NOMBRE DE COULEURS POSSIBLES
      NBCOLO=256
      stereo=.false.
      RETURN
2     CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      COLOR=I3
      if(stereo)then
         if(color.eq.vert)then
           color=3
         else
           color=61
         endif
         CALL NEWPEN(INT(EPAIS))
         CALL PENCLR(INT(EPAIS),COLOR)
         return
      endif
      if(color.eq.0)then
        color=9
      endif
      IF(COLOR.EQ.I3OLD) RETURN
      I3OLD = COLOR
      PRINT*,'ON A CHOISI LA COULEUR',COLOR,' DU SPECTRUM'
      CALL NEWPEN(INT(EPAIS))
      CALL PENCLR(INT(EPAIS),MOD(COLOR-1,9)+1)
      RETURN
3     CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE 0=CONTINUE 1=POINTILLE 2=TIRETE ...
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF(V1(1).GE.0.)THEN
        EPAIS=V1(1)/0.2
        CALL NEWPEN(INT(EPAIS))
        CALL PENCLR(INT(EPAIS),MOD(COLOR-1,8)+1)
      ENDIF
      IF(I1.GE.0)THEN
         TYPE=I1
      ENDIF
      RETURN
4     CONTINUE
C    LIGNE
C     V1,V2  EXTREMITES DE LA LIGNE (REAL)
      PARIEN =.TRUE.
      IF(TYPE.LT.0.)RETURN
      if(.not.face)then
        CALL TONFLG(0)
        X(1)=V1(1)
        Y(1)=V1(2)
        X(2)=V2(1)
        Y(2)=V2(2)
        IF(TYPE.EQ.0)THEN
C         CONTINUE
          CALL PLOT(X(1),Y(1),3)
          CALL PLOT(X(2),Y(2),2)
        ELSEIF(TYPE.EQ.1)THEN
          CALL DASHLN(X,Y,2,0.1,0.1)
        ELSEIF(TYPE.EQ.2)THEN
          CALL DASHLN(X,Y,2,0.2,0.1)
        ELSE
          CALL DASHLN(X,Y,2,0.2,0.2)
        ENDIF
      else
        INDX=INDX+1
        IF(INDX.EQ.1)THEN
          X(INDX)=V1(1)
          Y(INDX)=V1(2)
        ELSE
          X(INDX)=V2(1)
          Y(INDX)=V2(2)
        ENDIF
      endif
      RETURN
5     CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     STRING=TEXT
      PARIEN =.TRUE.
      xx=v1(1)
      yy=v1(2)
      NC=I1
      IF(NC.EQ.1)THEN
C        PRINT*,'PERIF6:1 CARACTER:',STRING(1:1)
        IF(STRING(1:1).EQ.'+')THEN
          MARK=3
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSEIF(STRING(1:1).EQ.'*')THEN
          MARK=11
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSEIF(STRING(1:1).EQ.'.')THEN
          MARK=14
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSEIF(STRING(1:1).EQ.'X')THEN
          MARK=4
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSEIF(STRING(1:1).EQ.'x')THEN
          MARK=7
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSEIF(STRING(1:1).EQ.'0')THEN
          MARK=0
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSEIF(STRING(1:1).EQ.'O')THEN
          MARK=1
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSEIF(STRING(1:1).EQ.'o')THEN
          MARK=5
          CALL SYMBOL(xx,yy,TAILLE,MARK,0.0,-1)
        ELSE
C         PAS CENTRE
          CALL SYMBOL(xx,yy,TAILLE,STRING(1:I1),SENS,NC)
        ENDIF
      ELSE
c        centrage :deplacement normal
        nx=-sin(sens*pi/180.)*taille*deltay
        ny= cos(sens*pi/180.)*taille*deltay
c        centrage : deplacement longitudinal
        dx=cos(sens*pi/180.)*i1*taille*deltax
        dy=sin(sens*pi/180.)*i1*taille*deltax
        xx=xx-dx-nx
        yy=yy-dy-ny
        CALL SYMBOL(xx,yy,TAILLE,STRING(1:I1),SENS,NC)
      ENDIF
      RETURN
6     CONTINUE
C     DEBUT AS
C     I1=NOM
      RETURN
7     CONTINUE
C     FIN AS
      RETURN
8     CONTINUE
C     CARACTERISTIQUE DE TRACE DU TEXTE
C     V1(1)=TAILLE DU TEXTE EN CENTIMETRES
C     V2(1)=SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C     I1=JEUX
C     ON CHERCHE LA POLICE QUI A LA TAILLE LA PLUS
C           PROCHE DE CELLE DEMANDEE
      IF(V1(1).LT.0)RETURN
      TAILLE=V1(1)
      SENS=V2(1)*90.
      RETURN
9     CONTINUE
C     DEBUT DE FACETTE
      FACE=.TRUE.
      INDX=0
      RETURN
10    CONTINUE
C     FIN DE FACETTE
      FACE=.FALSE.
      CALL TONFLG(1)
      CALL TONCLR(COLOR)
C     ON REMPLIT LA COURBE
      CALL TONE(X,Y,INDX,1)
      RETURN
11    CONTINUE
C     CLEAN DE L'ECRAN  (FIN DE CE TRACE)
      CALL PLOT(0.,0.,-999)
      IF(PARIEN) THEN
       CALL CUT(-1)
       NBPLOT = NBPLOT +1
      ENDIF
      PARIEN = .FALSE.
      RETURN
12    CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
13    CONTINUE
C     OPEN DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
14    CONTINUE
C     CLOSE
      RETURN
15    CONTINUE
C     KILL DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
16    CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
17    CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO= TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(2)=19.3
      V1(3)=0.
      V1(4)=27.2
      RETURN
18    CONTINUE
C     TESTE SI LE SEGMENT EXISTE
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C     RENVOIE DANS I2 :
C            0 SI NOM EXISTE
C            #0 SI NOM N'EXISTE PAS
      RETURN
19    CONTINUE
C     RENVOIE LE NOM DU SEGMENT SUIVANT
C     EN ENTREE:
C       I1=1 INITIALISATION DE LA RECHERCHE DES NOMS
C       I1=0 NOM SUIVANT
C     EN SORTIE:
C       I2=0 SI LA CLE SUIVANTE EXISTE
C       I2=1 S'IL N|Y A PLUS DE CLE
C       ICH(1)..(3) =NOM DE LA CLE
      RETURN
20    CONTINUE
C     UPDATE DES MODIFICATIONS (FIN DE CE TRACE)
      CALL PLOT(0.,0.,-999)
      IF(PARIEN) THEN
        CALL CUT(-1)
        NBPLOT = NBPLOT + 1
      ELSE
        PRINT *,' UPDATE DE MODIF (DESSIN VIDE)'
      ENDIF
      PARIEN = .FALSE.
      RETURN
21    CONTINUE
C     FIN
      IF(PARIEN) THEN
        CALL CUT(-1)
        NBPLOT = NBPLOT + 1
      ENDIF
      PRINT *,'PERIF6:SPECTRUM: ON A ',NBPLOT,' DESSIN(S) DIFFERENT(S)'
      CALL PLOT(0.,0.,999)
      PRINT*,'GENERATE RASTER FILE RASTER.VERS FROM V9INT.DAT'
      CALL EXEC('//DN600/VERSAPLOT9.2/PHASE2/RASTER')
      IF(PARIEN) THEN
        PRINT*,'SEND THE PLOT TO THE SPECTRUM VIA THE PRINT SERVER'
        call exec('prf_modulef raster.vers -pr spectrum -nc -d')
      ENDIF
      PARIEN = .FALSE.
      RETURN
22    CONTINUE
C     STEREO  I1=1 (OUI) I1=0 (NON)
      if(i1.eq.1)then
        stereo=.true.
      else
        stereo=.false.
      endif
      i3old=-1
      i2=0
      RETURN
23    CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
       V1(1)=R(COLOR)
       V2(1)=V(COLOR)
       V3(1)=B(COLOR)
       RETURN
24    CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
      RR=V1(1)
      VV=V2(1)
      BB=V3(1)
C     RECHERCHE DE LA COULEUR DE LA SPECTRUM LA PLUS PROCHE DE RR,VV,BB
      D=1.E+30
      DO 2000 I=1,256
        D1=max(abs(RR-R(I)),abs(VV-V(I)),abs(BB-B(I)))
        IF(D1.LT.D)THEN
          COLOR=I
          D=D1
        ENDIF
2000  CONTINUE
      IF(COLOR.EQ.I3OLD) RETURN
      I3OLD = COLOR
      PRINT*,'ON A CHOISI LA COULEUR',COLOR,' DU SPECTRUM'
      CALL NEWPEN(INT(EPAIS))
      CALL PENCLR(INT(EPAIS),MOD(COLOR-1,8)+1)
      RETURN
25    CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
      I1=NBCOLO
      RETURN
26    CONTINUE
c    settbc: force v1(1:),v2(1:),v3(1:) [0...1] dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             renvoie i3=0 si table modifiable sinon i3=-1
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c      PRINT*,'SPECTRUM: IMPOSSIBLE DE MODIFIER LA TABLE DE COULEUR'
      i3=-1
      RETURN
27    CONTINUE
c     inqtbc: renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
c             les indices i1 et i2 varient entre 0 et nbcolo-1
       j=0
       do 2701 i=i1,i2
         j=j+1
         v1(j)=r(i)
         v2(j)=v(i)
         v3(j)=b(i)
2701   continue
      RETURN
28    continue
c--------  clip hard ------------
c     v1(1:4)
      RETURN
29    continue
c     inqfac: i1=0 si effacement selectif
      i1=0
      return
30    continue
c     inqcur: i1=0 si existe des entrees
      i1=1
      return
31    CONTINUE
C     INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
C             I1=1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
      I1=0
      RETURN
32    CONTINUE
C     CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
      DELTAX = V1(1)
      DELTAY = V1(2)
      RETURN
33    continue
c      inquire du nombre maxi de segments geres---------- ( S.P. INQSGM)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement TOUTES
c                                                       ======
c     les instructions:
c                   12   dsplay
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
       i1=0
      return
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=color
      return
35    continue
c     hardcopy ( i1 =choix  1 | 2 )
      print*,'PAS DE HARD-COPY POUR PERIFB!'
      return

36    continue
c     commentaire dans string(1:i1)
c      print*,'%%%%%% ',string(1:i1),' %%%%%%'
      return

      END
