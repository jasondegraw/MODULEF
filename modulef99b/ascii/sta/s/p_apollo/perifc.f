C     VERSATEK  V80  ( soft apollo )
      SUBROUTINE PERIFC(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
      save
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/gpr.ins.ftn'
      include '/sys/ins/error.ins.ftn'
      include '/sys/ins/pad.ins.ftn'
      include '/sys/ins/gmf.ins.ftn'
      include '/sys/ins/pgm.ins.ftn'
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(*),ICODOP,I1,I2,I3
      CHARACTER *(*)STRING
C
      REAL PIS2,PI
      PARAMETER( PIS2=1.570796,PI=3.141592653)
C
C     TAILLE D'UN CARACTERE
      INTEGER*2 TXSIZE(2)
      INTEGER IBITDES,JEUX
C
 
      real r(0:1),v(0:1),b(0:1)
      integer nbcolo,color,j
 
      COMMON /BENSAPOLLO_ECRAN/ SIZE
      INTEGER*2 LENSID,IX(100),IY(100)
      INTEGER *2 P1(2),P2(2),P3(3)
      INTEGER INDX,K,IST,I,EPAIS,IDIF,ITYPE
      INTEGER*2 TAILLE
      REAL SENS,XX,YY,XX1,YY1,DELTAX,DELTAY
      REAL POUCE,LENGHT_X,LENGHT_Y,COEF
      PARAMETER (POUCE=2.56,LENGHT_X=11*POUCE,LENGHT_Y=8.5*POUCE
     &          ,COEF=200./POUCE)
C
      LOGICAL FACE,PARIEN
      INTEGER NBPLOT
      INTEGER ICONT,DISP_DESC
      CHARACTER*80 SID
C
C
      INTEGER STATUS
      INTEGER ATTRIBUTE_DESC_BITMAP,HI_PLANE_ID,BITMAP_DESC,BITMAP_C
      INTEGER PTR_BITMAP
      INTEGER*2 SIZE(2),BITMAP_WIDTH
      INTEGER*2 STREAM
      INTEGER*2 BPI
      LOGICAL BLACK_WHITE
C
C
      CHARACTER NAMFIL*17
      INTEGER UNIT
C
C
      data nbcolo/2/
      data r/1.,0./,v/1.,0./,b/1.,0./
      DATA ICONT/0/
C
C
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
        if(    icodop.eq.-1)then ! impression dans i1= numero d'ordre
          call wchari(i1,'VERSATEK (V80 logiciel INRIA-APOLLO)')
          return
        elseif(icodop.eq.-2)then ! definition des parametre 
c                                !d'appel avec dialogue
          return
        elseif(icodop.eq.-3)then ! parametres par defauts 
C                                !( sans dialogue) 
          return
        endif
      PRINT*,'ERREUR PERIFC VERSATEC. CODOP INCONNU',ICODOP
      RETURN
 
1     CONTINUE
C     ICH(1)=NUMERO DE FICHIER
      PRINT*,'INITIALISATION DE PERIFC VERSATEK'
      PARIEN = .FALSE.
      NBPLOT = 0
      ICONT=ICONT+1
      SIZE(1)=16
      SIZE(2)=16
      CALL GPR_$INIT(GPR_$NO_DISPLAY,INT2(0),SIZE,INT2(0),BITMAP_DESC
     . ,STATUS)
      CALL PRINT_ERROR('GPR_$INIT',STATUS)
      CALL GPR_$INQ_BITMAP(BITMAP_C,STATUS)
      SIZE(1)=2040
      SIZE(2)=1500
      ITYPE=0
      EPAIS=1
      JEUX=0
      TAILLE=11
      SENS=0.
      DELTAX = 0
      DELTAY = 0
      FACE=.FALSE.
      INDX=1
      namfil='/tmp/softcopy    '
      i=0
6789  continue
      i=i+1
C     DEMANDE D'UN NOM DE LIBRE
      CALL GETUNF(UNIT,NAMFIL(1:13),NAMFIL(14:17))
      CALL GMF_$OPEN(NAMFIL,INT2(17),GMF_$OVERWRITE,STREAM
     .        ,IST)
      IF(IST.NE.0)THEN
        PRINT*,'PERIFC:ERREUR DANS GMF_OPEN DE :',NAMFIL
        if(i.lt.64)goto 6789
        PRINT*,'On abandonne apres 64 essais infructueux'
        CALL TILT
      ENDIF
      BLACK_WHITE=.TRUE.
      BPI=200
C
C               ------------------------------------
C
      HI_PLANE_ID=0
C       ALLOUE UNE STRUCTURE QUI CONTIENT LES ATTRIBUTS INITIAUX, ET
C            RENVOIE LE DESCRIPTEUR DE LA STRUCTURE
      CALL GPR_$ALLOCATE_ATTRIBUTE_BLOCK(ATTRIBUTE_DESC_BITMAP,STATUS)
      CALL PRINT_ERROR('GPR_$ALLOCATE_ATTRIBUTE_BLOCK',STATUS)
C       ALLOUE UNE BITMAP SANS REMISE A ZERO
      CALL GPR_$ALLOCATE_BITMAP_NC(SIZE,HI_PLANE_ID
     .   ,ATTRIBUTE_DESC_BITMAP,BITMAP_DESC,STATUS)
      CALL PRINT_ERROR('GPR_$ALLOCATE_BITMAP_NC',STATUS)
C       DEFINIE CETTE BITMAP COMME COURANTE
      CALL GPR_$SET_BITMAP(BITMAP_DESC,STATUS)
      CALL PRINT_ERROR('GPR_$SET_BITMAP',STATUS)
C       RECUPERE POINTER SUR LA BITMAP
      CALL GPR_$INQ_BITMAP_POINTER(BITMAP_DESC,PTR_BITMAP
     .      ,BITMAP_WIDTH,STATUS)
      CALL PRINT_ERROR('GPR_$INQ_BITMAP_POINTER',STATUS)
C
C
      CALL GPR_$SET_CLIPPING_ACTIVE(.TRUE.,IST)
      CALL PRINT_ERROR('GPR_$SET_CLIPPING_ACTIVE',IST)
 
      CALL GPR_$CLEAR(0,IST)
C     INIT DES POLICES DE CARACTERES
      CALL FONTS(-1,JEUX,TAILLE,EPAIS)
C     MATERIALISATION DU PAD
      CALL GPR_$SET_TEXT_BACKGROUND_VALUE(-1,IST)
      CALL GPR_$SET_LINESTYLE(GPR_$SOLID,INT2(0),IST)
      CALL GPR_$MOVE(INT2(1)         ,INT2(1)         ,IST)
      CALL GPR_$LINE(INT2(-1)+SIZE(1),INT2(1)         ,IST)
      CALL GPR_$LINE(INT2(-1)+SIZE(1),INT2(-2)+SIZE(2),IST)
      CALL GPR_$LINE(INT2(1)         ,INT2(-2)+SIZE(2),IST)
      CALL GPR_$LINE(INT2(1)         ,INT2(1)         ,IST)
      CALL GPR_$SET_FILL_VALUE(1,IST)
      CALL GPR_$SET_TEXT_VALUE(1,IST)
      CALL GPR_$SET_DRAW_VALUE(1,IST)
      color=1
      RETURN
 
2     CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      color=min(max(i3,0),1)
      CALL GPR_$SET_FILL_VALUE(color,IST)
      CALL GPR_$SET_TEXT_VALUE(color,IST)
      CALL GPR_$SET_DRAW_VALUE(color,IST)
      RETURN
 
3     CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      ITYPE=I1
      EPAIS=MAX(V1(1)*COEF/10.+0.5,1.)
311   CONTINUE
      IF(ITYPE.EQ.0)THEN
C       EN CONTINUE
        CALL GPR_$SET_LINESTYLE(GPR_$SOLID,INT2(ITYPE),IST)
        CALL PRINT_ERROR('PERIFC:GPR_$SET_LINESTYLE',IST)
      ELSEIF(ITYPE.GT.0)THEN
        CALL GPR_$SET_LINESTYLE(GPR_$DOTTED,INT2(ITYPE),IST)
        CALL PRINT_ERROR('PERIFC:GPR_$SET_LINESTYLE',IST)
      ENDIF
      RETURN
 
4     CONTINUE
C    LIGNE
C     V1,V2  EXTREMITES DE LA LIGNE (REAL)
      IF(ITYPE.LT.0)RETURN
      PARIEN = .TRUE.
      IF(.NOT.FACE)THEN
        XX=V1(1)*COEF
        YY=V1(2)*COEF
        XX1=V2(1)*COEF
        YY1=V2(2)*COEF
        IF(EPAIS.LE.1)THEN
          IX(1)=INT2(MAX(-32766.,MIN(32766.,XX)))
          IY(1)=INT2(MAX(-32766.,MIN(32766.,FLOAT(SIZE(2))-YY)))
          IX(2)=INT2(MAX(-32766.,MIN(32766.,XX1)))
          IY(2)=INT2(MAX(-32766.,MIN(32766.,FLOAT(SIZE(2))-YY1)))
          CALL GPR_$MULTILINE(IX,IY,INT2(2),IST)
        ELSE
          CALL THICK_L(XX,YY,XX1,YY1,EPAIS)
        ENDIF
      ELSE
C       MODE FACETTE
C       ON MET LES SOMMETS EN TABLEAU
        IF(INDX.EQ.1)THEN
          XX=V1(1)*COEF
          YY=V1(2)*COEF
          IX(INDX)=INT2(MAX(-32766.,MIN(32766.,XX)))
          IY(INDX)=INT2(MAX(-32766.,MIN(32766.,FLOAT(SIZE(2))-YY)))
          INDX=INDX+1
          XX=V2(1)*COEF
          YY=V2(2)*COEF
          IX(INDX)=INT2(MAX(-32766.,MIN(32766.,XX)))
          IY(INDX)=INT2(MAX(-32766.,MIN(32766.,FLOAT(SIZE(2))-YY)))
          INDX=INDX+1
        ELSE
          XX=V2(1)*COEF
          YY=V2(2)*COEF
          IX(INDX)=INT2(MAX(-32766.,MIN(32766.,XX)))
          IY(INDX)=INT2(MAX(-32766.,MIN(32766.,FLOAT(SIZE(2))-YY)))
          INDX=INDX+1
        ENDIF
      ENDIF
      RETURN
 
5     CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     STRING=TEXT
      PARIEN = .TRUE.
      XX=V1(1)*COEF
      YY=V1(2)*COEF
      IF(I1.EQ.1
     +    .AND.(STRING(1:1).EQ.'.'
     +    .OR.STRING(1:1).EQ.'+'
     +    .OR.STRING(1:1).EQ.'*'
     +    .OR.STRING(1:1).EQ.'O'))THEN
        CALL GPR_$INQ_TEXT_EXTENT(STRING,INT2(1),TXSIZE,IST)
        XX=XX-TXSIZE(1)/2
        YY=YY-TXSIZE(2)/2
      ENDIF
      IX(1)=INT2(MAX(-32766,MIN(32766,INT(XX))))
      IY(1)=INT2(MAX(-32766,MIN(32766,INT4(SIZE(2))-INT(YY))))
      CALL GPR_$MOVE(IX(1),IY(1),IST)
      CALL GPR_$TEXT(STRING,INT2(I1),IST)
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
C     I1=JEUX SI I1=0 ON CHERCHE LA POLICE QUI A LA TAILLE LA PLUS
C           PROCHE DE CELLE DEMANDEE
C             SI I1 #0 ON PREND LA POLICE I1
      TAILLE=V1(1)*COEF
      JEUX=I1
      SENS=V2(1)
      CALL FONTS(0,JEUX,TAILLE,EPAIS)
      IF(SENS.GT.7*PI/4..OR.SENS.LT.PI/4.)THEN
        CALL GPR_$SET_TEXT_PATH(GPR_$RIGHT,IST)
      ELSEIF(SENS.LT.3*PI/4.)THEN
        CALL GPR_$SET_TEXT_PATH(GPR_$UP,IST)
      ELSEIF(SENS.LT.5*PI/4.)THEN
        CALL GPR_$SET_TEXT_PATH(GPR_$LEFT,IST)
      ELSE
        CALL GPR_$SET_TEXT_PATH(GPR_$DOWN,IST)
      ENDIF
      RETURN
C
9     CONTINUE
C     DEBUT DE FACETTE
      FACE=.TRUE.
      INDX=1
      RETURN
C
10    CONTINUE
C     FIN DE FACETTE
      FACE=.FALSE.
      INDX=INDX-1
      CALL GPR_$SET_FILL_VALUE(0,IST)
      CALL GPR_$START_PGON(IX(1),IY(1),IST)
      CALL GPR_$PGON_POLYLINE(IX(2),IY(2),INT2(INDX-1),IST)
      CALL GPR_$CLOSE_FILL_PGON(IST)
      CALL GPR_$SET_FILL_VALUE(1,IST)
      CALL GPR_$SET_TEXT_VALUE(1,IST)
      CALL GPR_$SET_DRAW_VALUE(1,IST)
      RETURN
C
11    CONTINUE
C     CLEAN DE L'ECRAN
C      ECRITURE DE LA BITMAP
      IF(PARIEN) THEN
        NBPLOT = NBPLOT +1
        CALL GMF_$COPY_PLANE(STREAM,BLACK_WHITE,BPI,PTR_BITMAP
     +                      ,SIZE(1),SIZE(2),BITMAP_WIDTH,STATUS)
        CALL PRINT_ERROR('GMF_$COPY_PLANE',STATUS)
        CALL GPR_$CLEAR(0,IST)
C       MATERIALISATION DU PAD
        CALL GPR_$SET_LINESTYLE(GPR_$SOLID,INT2(0),IST)
        CALL GPR_$MOVE(INT2(1)         ,INT2(1)         ,IST)
        CALL GPR_$LINE(INT2(-1)+SIZE(1),INT2(1)         ,IST)
        CALL GPR_$LINE(INT2(-1)+SIZE(1),INT2(-2)+SIZE(2),IST)
        CALL GPR_$LINE(INT2(1)         ,INT2(-2)+SIZE(2),IST)
        CALL GPR_$LINE(INT2(1)         ,INT2(1)         ,IST)
      ENDIF
      PARIEN = .FALSE.
      GOTO 311
 
12    CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      GOTO 20
C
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
 
16    CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
 
17    CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO= TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
      V1(1)=0.
      V1(2)=SIZE(1)/COEF
      V1(3)=0.
      V1(4)=SIZE(2)/COEF
      RETURN
C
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
 
20    CONTINUE
C     UPDATE DES MODIFICATIONS
C               ------------------------------------
C
C      ECRITURE DE LA BITMAP
      IF(PARIEN) THEN
       CALL GMF_$COPY_PLANE(STREAM,BLACK_WHITE,BPI,PTR_BITMAP
     .       ,SIZE(1),SIZE(2),BITMAP_WIDTH,STATUS)
       CALL PRINT_ERROR('GMF_$COPY_PLANE',STATUS)
       NBPLOT = NBPLOT +1
      ENDIF
      PARIEN = .FALSE.
      RETURN
 
21    CONTINUE
C     FIN
      ICONT=0
      IF(PARIEN) THEN
        NBPLOT = NBPLOT +1
C       ECRITURE DE LA BITMAP on double
        CALL GMF_$COPY_PLANE(STREAM,BLACK_WHITE,BPI,PTR_BITMAP
     .       ,SIZE(1),SIZE(2),BITMAP_WIDTH,STATUS)
        CALL PRINT_ERROR('GMF_$COPY_PLANE',STATUS)
      ENDIF
      CALL GMF_$COPY_PLANE(STREAM,BLACK_WHITE,BPI,PTR_BITMAP
     .       ,SIZE(1),SIZE(2),BITMAP_WIDTH,STATUS)
      CALL PRINT_ERROR('GMF_$COPY_PLANE',STATUS)
      PRINT *,' PERIFC VERSATEC: ON IMPRIME LES ',NBPLOT,' DESSIN(S)'
      CALL GMF_$CLOSE(STREAM,STATUS)
      CALL PRINT_ERROR('GMF_$CLOSE',STATUS)
      IF(PARIEN.or.nbplot.ne.0) THEN
        PRINT *,' PERIFC VERSATEC: ON ENVOIE LE FICHIER DE DESSIN'
        call exec('prf_f3d -gmf -nc -d '//namfil)
      ENDIF
      CALL EXEC ('dlf '//namfil)
C     DESALLOUE LES BIT_MAP
      CALL GPR_$SET_BITMAP(BITMAP_C,STATUS)
      CALL GPR_$DEALLOCATE_ATTRIBUTE_BLOCK(ATTRIBUTE_DESC_BITMAP,STATUS)
      CALL PRINT_ERROR('GPR_$DEALLOCATE_ATTR',STATUS)
      CALL GPR_$DEALLOCATE_BITMAP(BITMAP_DESC,STATUS)
      CALL PRINT_ERROR('GPR_$DEALLOCATE_BITMAP',STATUS)
      CALL GPR_$TERMINATE(.FALSE.,IST)
      CALL PRINT_ERROR('GPR_$TERMINATE',IST)
      RETURN
 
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
c     settbc: force v1(1:),v2(1:),v3(1:) [0...1]
c                   dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             renvoie i3=0 si table modifiable sinon i3=-1
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c        print*,'perifc table de couleur non modifiable'
       i3=-1
      RETURN
 
27    CONTINUE
c     inqtbc: renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
c             les indices i1 et i2 varient entre 0 et nbcolo-1
       j=0
       do i=i1,i2
         j=j+1
         v1(j)=r(i)
         v2(j)=v(i)
         v3(j)=b(i)
       enddo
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
      print*,'PAS DE HARD-COPY POUR PERIFC!'
      return

36    continue
c     commentaire dans string(1:i1)
c      print*,'%%%%%% ',string(1:i1),' %%%%%%'
      return

      END
