      SUBROUTINE PERIF7(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
C     PERIPHERIQUE IMPRIMANTE
      SAVE
      CHARACTER *(*)STRING
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(100)
C
c     table de couleur
      real r(0:1),v(0:1),b(0:1),DELTAX,DELTAY
      INTEGER NBCOLO,color
      INTEGER X1,Y1,X2,Y2,count,ietiq,ietyp,i,nxx,j,nyy,icodop,i1,i2,i3
      integer ityp,nx,ny
      PARAMETER (NX=130,NY=80)
      CHARACTER ICAR*1,TYPE*6,ECRAN(NY)*132,FORMA*9
      INTEGER LIGNE(NY),TAB(2,10)
      real cx,cy
C     1 : TK  2 : HP  3 : SC  4 : FA  5 : VER  6 : IMP
      REAL CM(2,10)
      DATA CM/ 35.,27. , 23.,30. , 25.,20. , 19.,24. , 29.,21. ,
     &         32.5,17. , 8*0. /
      DATA TAB/ 130,60  , 78,40  , 79,24  , 79,72  , 130,55 ,
     &          128,55  , 8*0 /
      data nbcolo/2/
      data r/1.,0./,v/1.,0./,b/1.,0./
C
      DATA TYPE/'*.-+  '/
      DATA ITYP/0/
C
C
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
c                                {interrogation du device}
      if(icodop.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    icodop.eq.-1)then
          call wchari(i1,'IMPRIMANTE')
          return
c                                       { definition des parametre d'app
        elseif(icodop.eq.-2)then
          ich(1)=6
          call rintg(' Etiquette logique',ich(1),1,95)
          call wchars('        type de l''imprimante:')
          call wchars('             =1 : TEKTRONIX')
          call wchars('             =2 : HP')
          call wchars('             =3 : SCORPION')
          call wchars('             =4 : FACIT')
          call wchars('             =5 : VERSATEC')
          call wchars('             =6 : IMPRIMANTE')
          ich(2)=6
          call rintg(' Choisisez le type de votre imprimante'
     +       ,ich(2),1,6)
          return
c                                       { parametres par defauts ( sans
        elseif(icodop.eq.-3)then
          ich(1)=6
          ich(2)=6
          return
        endif
      endif
      PRINT*,'ERREUR PERIF7 IMPRIMANTE. CODOP INCONNU',ICODOP
      RETURN
1     CONTINUE
C     INITIALISATION
C     ICH = ETIQUETTE LOGIQUE DE L'IMPRIMANTE
      IETIQ=ICH(1)
      IF(IETIQ.LE.0.AND.IETIQ.GE.100)IETIQ=6
      IETYP = MIN(MAX(ICH(2) + 1,1),6)
      NXX = TAB(1,IETYP)
      NYY = TAB(2,IETYP)
      CX = NXX / CM(1,IETYP)
      CY = NYY / CM(2,IETYP)
      PRINT*,'INITIALISATION DE PERIF7 IMPRIMANTE SUR:',IETIQ
     &      ,' ECRAN NX,NY:',NXX,NYY,'cx cy',cx,cy
      WRITE (FORMA,'(''(1X,A'',I3,'')'')') NXX
      ITYP=0
110   CONTINUE
      DO 100 J=1,NY
100   ECRAN(J)(1:)=' '
      color=1
      DELTAX = 0
      DELTAY = 0
      count=0
      RETURN
2     CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      if(i3.ge.0)color=min(i3,1)
      RETURN
3     CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF(I1.NE.ITYP)THEN
        ITYP=I1
      ENDIF
      RETURN
4     CONTINUE
C    LIGNE
C     V1,V2  EXTREMITEES DE LA LIGNE (REAL)
      IF(ITYP.LT.0)RETURN
      count=1
      X1=V1(1)*CX
      Y1=V1(2)*CY
      X2=V2(1)*CX
      Y2=V2(2)*CY
      X1=MAX(MIN(X1,NX),1)
      Y1=MAX(MIN(Y1,NY),1)
      X2=MAX(MIN(X2,NX),1)
      ICAR = TYPE(ITYP+1:ITYP+1)
      Y2=MAX(MIN(Y2,NY),1)
      CALL PXL1G1(X1,Y1,X2,Y2,ECRAN,NX,NY,ICAR)
      RETURN
5     CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     ICH=TEXT
      IF(ITYP.LT.0)RETURN
      count=1
      X1=V1(1)*CX-i1*deltax
      Y1=V1(2)*CY-deltay
      X1=MAX(MIN(X1,NX),1)
      Y1=MAX(MIN(Y1,NY),1)
      ECRAN(Y1)(X1:MIN(NX-1,X1+I1-1))=STRING(1:I1)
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
      IF(V1(1).EQ.-1.)RETURN
      RETURN
9     CONTINUE
C     DEBUT DE FACETTE
      RETURN
10    CONTINUE
C     FIN DE FACETTE
       RETURN
11    CONTINUE
C     CLEAN DE L'ECRAN
      WRITE(IETIQ,111)
111   FORMAT(1H1)
      GOTO 110
12    CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      WRITE(IETIQ,111)
      DO 121 I=NYY,1,-1
        WRITE(IETIQ,FORMA) ECRAN(I)(1:NXX)
121   CONTINUE
      count=0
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
C     ONTO = TAILLE DE L'ECRAN EN CENTIMETRES   (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(3)=0.
      V1(2) = CM(1,IETYP)
      V1(4) = CM(2,IETYP)
      RETURN
C
18    CONTINUE
C     TESTE SI LE SEGMENT EXISTE
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C     RENVOIE DANS I2 :
C            0 SI NOM EXISTE
C            #0 SI NOM N'EXISTE PAS
      RETURN
C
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
C     UPDATE DES MODIFICATIONS
      GOTO 12
C
21    CONTINUE
C     FIN
      if(count.ne.0)then
        WRITE(IETIQ,111)
        DO 210 I=NYY,1,-1
          WRITE(IETIQ,FORMA) ECRAN(I)(1:NXX)
210     CONTINUE
      endif
      RETURN
C
22    CONTINUE
C     STEREO  I1=1 (OUI) I1=0 (NON)
      i2=-1
      RETURN
23    CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
       V1(1)=r(color)
       V2(1)=v(color)
       V3(1)=b(color)
       RETURN
24    CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
        if(v1(1).eq.r(0).and.v2(1).eq.v(0).and.v3(1).eq.b(0))then
          color=0
        else
          color=1
        endif
      RETURN
25    CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
      I1=NBCOLO
      RETURN
26    CONTINUE
c     settbc: in:
c              v1(1:),v2(1:),v3(1:),i1,i2
c             out:
c              i3
c             force v1(1:),v2(1:),v3(1:) [0..1] dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             renvoie i3=0 si table modifiable sinon i3#0
        i3=-1
      RETURN
27    CONTINUE
c     inqtbc: in:
c               i1,i2
c             out
c               v1(1:),v2(1:),v3(1:)
c             renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             on renvoie i2-i1+1 valeurs
c             remarque: pour i1=0 on a la couleur du fond
       j=0
       DO 2701 I=I1,I2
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
      i1=1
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
c     si i1 >0 cela signifie que l'on gere correctement TOUTES les instr
c                                                       ======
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
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 )
      PRINT*,'PAS DE HARD-COPY POUR PERIF7!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
