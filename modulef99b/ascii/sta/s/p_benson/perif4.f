C     BENSON
      SUBROUTINE PERIF4(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
      SAVE
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(*),ICODOP
      CHARACTER *(*)STRING
 
C
      INTEGER BUF(128),NUMFIC,COLOR,nbcolo,nbloc,i,j,iepais
      parameter(nbcolo=3)
      REAL PIS2,R(0:nbcolo-1),V(0:nbcolo-1),B(0:nbcolo-1),DD,dd1
      integer i1,i2,i3,ityp,lbuf,ios
      real deltax,deltay,nx,ny,dx,dy,s,t,x,y,xmax,xx,yy
      character namfil*72
C
      DATA PIS2/1.570796/
      DATA R/1.,1.,0./
      DATA V/1.,0.,1./
      DATA B/1.,0.,0./
C
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
c     !interrogation du device
      if(icodop.lt.0)then
c       ! impression dans i1= numero d'ordre
        if(    icodop.eq.-1)then
          call wchari(i1,'BENSON            sortie uniquement')
          return
c       ! definition des parametre d'appel avec dialogue
        elseif(icodop.eq.-2)then
          ich(1)=17
          string(1:ich(1))='/tmp/benson'
          call rchars('Nom du fichier BENSON?',string,ich(1))
          return
c       ! parametres par defauts ( sans dialogue) 
        elseif(icodop.eq.-3)then
          ich(1)=17
          string(1:ich(1))='/tmp/benson'
          return
        endif
      endif
      PRINT*,'ERREUR PERIF4 BENSON. CODOP INCONNU',ICODOP
      RETURN
 
 
1     CONTINUE
C     INITIALISATION
      PRINT*,'INITIALISATION DU PERIF4 : BENSON'
      NBLOC=1
      i=0
6789  continue
      namfil=string(1:ich(1))
      i=i+1
      call getunf(numfic,namfil(1:ich(1)),namfil(ich(1)+1:ich(1)+4))
      print*,' BENSON: etiquette logique=',numfic
     +      ,'  nom fichier=',namfil(1:ich(1)+4)
      open(numfic,file=namfil(1:ich(1)+4),form='formatted',status='new',
     +        iostat=ios)
      if(ios.ne.0) then
        print *,'BENSON: fatal erreur a l''ouverture du fichier',ios
        if(i.lt.64)goto 6789
        stop 'BENSON: On abandonne apres 64 essais infructueux'
      endif
      DELTAX = 0
      DELTAY = 0
      ITYP=1
      IEPAIS=1
      S=0.
      T=.5
      X=0.
      Y=0.
      XMAX=0.
      LBUF=128
      CALL IBENA(BUF,LBUF,NUMFIC)
      CALL PNUMA(X,Y,NBLOC,X,Y)
      COLOR=1
      RETURN
 
2     CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      COLOR=MIN(MAX(I3,0),2)
      if(color.ne.0)then
       CALL PLUMA(COLOR)
      endif
      RETURN
 
3     CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      ITYP=I1
      IF(ITYP.GE.0)ITYP=MOD(ITYP,5)+1
      IEPAIS=IFIX(V1(1)/.33)
      IEPAIS=MOD(IEPAIS,7)+1
      RETURN
 
4     CONTINUE
C    LIGNE
C     V1,V2  EXTREMITES DE LA LIGNE (REAL)
      IF(ITYP.LE.0.or.color.eq.0)RETURN
      XX=V1(1)
      YY=V1(2)
      XMAX=AMAX1(XMAX,XX,YY)
      CALL TRAA(XX,YY,0)
      XX=V2(1)
      YY=V2(2)
      GOTO(71,72,73,74,75),ITYP
71    CALL BETEPA(XX,YY,1,IEPAIS)
      RETURN
72    CALL BETIRA(XX,YY,1,0.2,0.2,0.2,IEPAIS,1)
      RETURN
73    CALL BETIRA(XX,YY,1,0.8,0.2,0.2,IEPAIS,1)
      RETURN
74    CALL BETIRA(XX,YY,1,0.4,0.2,0.4,IEPAIS,1)
      RETURN
75    CALL BETIRA(XX,YY,1,0.6,0.2,0.6,IEPAIS,1)
      RETURN
 
5     CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     ICH=TEXT
      IF(ITYP.LE.0.or.color.eq.0)RETURN
      X=V1(1)
      Y=V1(2)
      IF(I1.EQ.1)GOTO 91
92    CONTINUE
      CALL PCARA(X,Y,0,STRING,I1,T,T,COS(S*PIS2),SIN(S*PIS2))
      RETURN
91    CONTINUE
      J=0
      IF(STRING(1:1).EQ.'*')J=10
      IF(STRING(1:1).EQ.'+')J=9
      IF(STRING(1:1).EQ.'.')J=12
      IF(STRING(1:1).EQ.',')J=3
      IF(STRING(1:1).EQ.'|')J=27
      IF(STRING(1:1).EQ.'0')J=32
      IF(STRING(1:1).EQ.'O')J=16
      IF(J.EQ.0)GOTO 92
      CALL BECENA(X,Y,0,J,T,T,1.,0.)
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
      T=V1(1)
      S=V2(1)
      RETURN
 
9     CONTINUE
C     DEBUT DE FACETTE
      return
 
10    CONTINUE
C     FIN DE FACETTE
       RETURN
 
11    CONTINUE
C     CLEAN DE L'ECRAN
      NBLOC=999
      CALL PNUMA(0.,0.,NBLOC,0.,0.)
      RETURN
 
12    CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
 
13    CONTINUE
C     OPEN DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      NBLOC=MIN0(ICH(1),9999)
      CALL PNUMA(0.,0.,NBLOC,0.,0.)
      RETURN
 
14    CONTINUE
C     CLOSE
      CALL TRAA(0.,0.,0)
      RETURN
 
15    CONTINUE
C     KILL DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      return
 
16    CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
 
17    CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO= TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(2)=27.
      V1(3)=0.
      V1(4)=27.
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
20    CONTINUE
C     UPDATE DES MODIFICATIONS
      RETURN
C
21    CONTINUE
C     FIN
      NBLOC=9999
      CALL PNUMA(0.,0.,NBLOC,0.,0.)
      close(numfic)
      RETURN
C
22    CONTINUE
C     STEREO  I1=1 (OUI) I1=0 (NON)
      i2=-1
      RETURN
 
23    CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
         V1(1)=R(COLOR)
         V2(1)=V(COLOR)
         V3(1)=B(COLOR)
       RETURN
 
24    CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
      DD=1.E+30
      DO 2400 I=0,nbcolo
        DD1=max(abs(V1(1)-R(I)),abs(V2(1)-V(I)),abs(V3(1)-B(I)))
        IF(DD1.LT.DD)THEN
          COLOR=I
          DD=DD1
        ENDIF
2400  CONTINUE
      RETURN
 
25    CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
      I1=nbcolo
      RETURN
 
26    CONTINUE
c     settbc: force v1(1:),v2(1:),v3(1:) [0...1] dans la table de
c       couleur
c                   entre les indices i1 et i2 inclus
c             renvoie i3=0 si table modifiable sinon i3=-1
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c        print*,'perif4 table de couleur non modifiable'
        i3=-1
      RETURN
 
27    CONTINUE
c     inqtbc: renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
c             la table de couleur courante entre les indices i1 et i2
c       inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
      j=0
      DO 2700 I=i1,i2
        j=j+1
        V1(j)=R(I)
        V2(j)=V(I)
        V3(j)=B(I)
2700  CONTINUE
      RETURN
 
28    continue
c--------  clip hard ------------
c     v1(1:4)
      return
 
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
      I1=1
      RETURN
 
32    CONTINUE
C     CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
      DELTAX = V1(1)
      DELTAY = V1(2)
      RETURN
 
33    continue
c      inquire du nombre maxi de segments geres---------- ( S.P. INQSGM)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement TOUTES les
c       instructions:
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
 
 
35    continue
c     hardcopy ( i1 =choix  1 | 2 )
      print*,'PAS DE HARD-COPY POUR PERIF4!'
      return

36    continue
c     commentaire dans string(1:i1)
c      print*,'%%%%%% ',string(1:i1),' %%%%%%'
      return

      END
