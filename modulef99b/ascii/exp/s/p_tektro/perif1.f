      SUBROUTINE PERIF1(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
C       TEKTRONIX 4014 EN SORTIE
C
      SAVE
C
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(*),ICODOP,I1,I2,I3
      CHARACTER *(*)STRING
C
      INTEGER TYPE,EPAIS,TAILLE,HAUT(3),INDEX
      real DELTAX,DELTAY
      INTEGER IDIF,XX,YY,I,J,IX(2),IY(2)
      REAL COEF,nx,ny,dx,dy,sens
      CHARACTER*64 BUF
      INTEGER HIY,EXTRA,LOY,HIX,LOX,EXTRAX,EXTRAY
      INTEGER MASQ2,MASQ5
      PARAMETER (MASQ2=4,MASQ5=32)
C
      CHARACTER*1 ESC,FF,GS,US,CTYPE(0:4),CTAILL(1:4)
      INTEGER BIT6,BIT7
C
c     table de couleur
      real r(0:1),v(0:1),b(0:1)
      integer nbcolo,color
C
c      PARAMETER(ESC=CHAR(27),FF=CHAR(12),GS=CHAR(29),US=CHAR(31))
      PARAMETER(BIT6=2**5,BIT7=2**6)
C
      DATA CTYPE/'`','A','B','C','D'/
      DATA CTAILL/';',':','9','8'/
      data nbcolo/2/
      data r/0.,1./,v/0.,1./,b/0.,1./
C
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
c                                {interrogation du device}
      if(icodop.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    icodop.eq.-1)then
          call wchari(i1,'TEKTRONIX 4014 (generation directe du code)'
     +                //' (entrees possibles)')
          return
c                                       { definition des parametre d'app
        elseif(icodop.eq.-2)then
          return
c                                       { parametres par defauts ( sans
        elseif(icodop.eq.-3)then
          return
        endif
      endif
      PRINT*,'ERREUR PERIF1 TEKTRONIX 4014. CODOP INCONNU',ICODOP
      RETURN
1     CONTINUE
C     INITIALISATION
      PRINT*,'INITIALISATION PERIF1 TEKTRONIX'
      ESC=CHAR(27)
      FF=CHAR(12)
      GS=CHAR(29)
      US=CHAR(31)
      COEF=4095./35.75
      EPAIS=1
C       HAUTEURE EN UNITEES ECRAN DES SEPARATIONS DES CARACTERES HARD
      HAUT(1)=(3119/64+3119/58)/2
      HAUT(2)=(3119/58+3119/38)/2
      HAUT(3)=(3119/38+3119/35)/2
C         CLEAR DE L'ECRAN
      CALL WRITEK(ESC // FF)
C     ON ATTEND UNE SECONDE
      CALL WAITNS(1)
C     PETITE TAILLE DES CARACTERES
      INDEX=1
      TAILLE=HAUT(INDEX)
      DELTAX = 0.
      DELTAY = 0.
      sens=0.
      CALL WRITEK(ESC // CTAILL(INDEX))
C         TRACE TRAITS CONTINUE NORMAUX
      TYPE=0
      color=1
      RETURN
C
2     CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      if(i3.ge.0)color=min(i3,1)
      RETURN
C
3     CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      TYPE=I1
      IF(I1.GE.0) TYPE=MAX(MIN(I1,4),0)
      IF(V1(1).GE.0) EPAIS=MAX(1,INT(V1(1)*COEF/40.))
      RETURN
C
4     CONTINUE
C    LIGNE
C     V1,V2  EXTREMITES DE LA LIGNE (REAL)
      IF(TYPE.LT.0.or.color.eq.0)RETURN
C        DEBUT DU TRAIT
      IX(1)=MAX(MIN(4095.,V1(1)*COEF),0.)
      IY(1)=MAX(MIN(3119.,V1(2)*COEF),0.)
C          FIN DU TRAIT
      IX(2)=MAX(MIN(4095.,V2(1)*COEF),0.)
      IY(2)=MAX(MIN(3119.,V2(2)*COEF),0.)
      CALL WRITEK(GS // ESC // CTYPE(TYPE))
      CALL TKTHLI(IX,IY,EPAIS,-1)
      CALL WRITEK(US)
      RETURN
C
5     CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     STRING=TEXT
      IF(TYPE.LT.0.or.color.eq.0)RETURN
      XX=V1(1)*COEF
      YY=V1(2)*COEF
      IF(I1.EQ.1
     +    .AND.(STRING(1:1).EQ.'.'
     +    .OR.STRING(1:1).EQ.'+'
     +    .OR.STRING(1:1).EQ.'*'
     +    .OR.STRING(1:1).EQ.'O'))THEN
        XX=XX-TAILLE/3
        YY=YY-TAILLE/4
      else
c       centrage    (le texte est toujours horizontal)
        dx=taille*i1*deltax
        dy=taille*deltay
      ENDIF
      XX=MAX(MIN(4095.,XX-dx),0.)
      YY=MAX(MIN(3119.,YY-dy),0.)
C     POSITIONNEMENT DU TEXTE
      HIY=YY/2**7           +BIT6
      HIX=XX/2**7           +BIT6
      EXTRAY=MOD(YY,MASQ2)
      EXTRAX=MOD(XX,MASQ2)
      EXTRA=EXTRAX+4*EXTRAY     +BIT6+BIT7
C     SHIFT A DROITE
      LOY=MOD(YY/4,MASQ5)+BIT6+BIT7
      LOX=MOD(XX/4,MASQ5)     +BIT7
      BUF= GS // CHAR(HIY) // CHAR(EXTRA) //CHAR(LOY) // CHAR(HIX)
     &        // CHAR(LOX)
      CALL WRITEK( BUF(:6) // US)
      CALL WRITEK(STRING(:I1))
      CALL WRITEK( US )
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
      TAILLE=V1(1)*COEF
      INDEX=4
      IF(TAILLE.LT.HAUT(3))INDEX=3
      IF(TAILLE.LT.HAUT(2))INDEX=2
      IF(TAILLE.LT.HAUT(1))INDEX=1
      TAILLE=HAUT(INDEX)
      CALL WRITEK(ESC // CTAILL(INDEX))
      RETURN
C
9     CONTINUE
C     DEBUT DE FACETTE
      RETURN
C
10    CONTINUE
C     FIN DE FACETTE
      RETURN
C
11    CONTINUE
C     CLEAN DE L'ECRAN
      CALL WRITEK( ESC // FF)
C     ON ATTENT UNE SECONDE
      CALL WAITNS(1)
      CALL WRITEK(ESC // CTAILL(INDEX))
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
      return
16    CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
17    CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO= TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(2)=35.75
      V1(3)=0.
      V1(4)=V1(2)*3119./4095.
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
C     FIN   ( ON NETTOIE L'ECRAN)
      CALL WRITEK( ESC // FF)
      CALL WAITNS(1)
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
       I1=nbcolo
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
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2
C             INCLUS
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             on renvoie i2-i1+1 valeurs
c             remarque: pour i1=0 on a la couleur du fond
       j=0
       DO 2701 I=MIN(I1,I2),MAX(I2,I1)
         j=j+1
         V1(j)=r(i)
         V2(j)=v(i)
         V3(j)=b(i)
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
      i1=0
      return
31    CONTINUE
C     INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
c                        (le text soft est plus mauvais que le hard )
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
      PRINT*,'PAS DE HARD-COPY POUR PERIF1!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
