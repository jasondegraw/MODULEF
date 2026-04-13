      SUBROUTINE PERFSI(INSTRU,V1,V2,V3,I1,I2,I3,ICH,STRING)
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(  *),INSTRU,I1,I2,I3
      CHARACTER*(*) STRING
C ----------------------------------------------------------------------
C
C     PERIPHERIQUE SILICON GRAPHICS SUR IBM RS6000
C
C ----------------------------------------------------------------------
C PROGRAMMEUR : J-J DROUX  ECOLE POLYTECHNIQUE FEDERALE  LAUSANNE
C  MODIF        E. SALTEL        INRIA  MODULEF
C-----------------------------------------------------------------------
      SAVE
      external drwtxsi,drwlin,zcentr,zfndtc
      integer zfndtc
      integer zcentr
      INTEGER   IR,IG,IB,NX,NY,NCOLO
      INTEGER*2 RED,GREEN,BLUE
      INTEGER*2 ROUGE(0:255),VERT(0:255),BLEU(0:255)
      INTEGER   STRWID,GETPLA,WINOPE,GETCOL
      CHARACTER CHAR4*4, FONT*21
      real TAILLE
      double precision  angle
      real ctx,cty,sens,rtaille
      integer jeux,colorr
      REAL PXY(3,256),THICK
      INTEGER X1,Y1,X2,Y2
      INTEGER IAPPEL,indx,ISORTE(18),ITYP
      logical facet
      CHARACTER*7 NAME
      CHARACTER*21 SORTE(18)
      REAL PIXEL,DPROV,BB,GG,RR,DPROV2
      INTEGER ITAILLE,IC,IL,NN,IT,IW,IREP,I111,I,J,K,N,III,IPL,ICONT
      DATA NAME / 'MODULEF' /
      DATA PIXEL / 0.02734 /
      DATA SORTE / 'Times-Bold           ', 'Courier              ',
     &             'Helvetica            ', 'International        ',
     &             'Courier-BoldOblique  ', 'Courier-Oblique      ',
     &             'Helvetica-Bold       ', 'Helvetica-Oblique    ',
     &             'Helvetica-Medium     ', 'Helvetica-BoldOblique',
     &             'Boston               ', 'Iris                 ',
     &             'Screen               ', 'Times-Italic         ',
     &             'Courier-Bold         ', 'Times-BoldItalic     ',
     &             'Times-Roman          ', 'Screen-Bold          '/
      DATA ISORTE / 10,7,9,13,19,15,14,17,16,21,6,4,6,12,12,16,11,11 /
      DATA IAPPEL/0/
 1000 FORMAT(1X,33A4)
C
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),INSTRU
C     {INTERROGATION DU DEVICE}
C
      IF(INSTRU.LT.0)THEN
        IF(    INSTRU.EQ.-1)THEN
C         IMPRESSION DANS I1= NUMERO D'ORDRE
          CALL WCHARI(I1,'GL  SUR IBM RS6000     (ENTREES POSSIBLES)')
          RETURN
        ELSEIF(INSTRU.EQ.-2)THEN
C         DEFINITION DES PARAMETRE D'APPEL AVEC DIALOGUE
            DD=25.
            CALL RREAL('XMIN DE LA FENETRE EN % DE L''ECRAN',DD,0.,90.)
            ICH(1)=DD
            DD=25.
            CALL RREAL('YMIN DE LA FENETRE EN % DE L''ECRAN',DD,0.,90.)
            ICH(2)=DD
            DD=45.
            CALL RREAL('XMAX DE LA FENETRE EN % DE L''ECRAN',DD
     +                                       ,ICH(1)+5.,99.)
            ICH(3)=DD
            DD=45.
            CALL RREAL('YMAX DE LA FENETRE EN % DE L''ECRAN',DD
     +                                        ,ICH(2)+5.,99.)
            ICH(4)=DD
          RETURN
        ELSEIF(INSTRU.EQ.-3)THEN
C     { PARAMETRES PAR DEFAUTS ( SANS DIALOGUE) }
          ICH(1)=10
          ICH(2)=10
          ICH(3)=80
          ICH(4)=80
          RETURN
        ENDIF
      ENDIF
      PRINT*,'ERREUR PERFSI SILICON GRAPHICS ( IBM6000 ) CODOP INCONNU',
     &        INSTRU
      RETURN
 
    1 CONTINUE
C     INITIALISATION
      IF ( IAPPEL.NE.1 ) THEN
        IREP=ICH(1)
        IAPPEL = 1
        X1 = 1280*ICH(1)/100.
        X2 = 1280*ICH(3)/100.
        Y1 = 1024*ICH(2)/100.
        Y2 = 1024*ICH(4)/100.
        print*,'ecran   X=',x1,x2,'  Y=',y1,y2
c        X1 = 10
c        X2 = 1200
c        Y1 = 180
c        Y2 = 990
        THICK=0.1
        ITYP=0
        ANGLE=0.d00
cx        CALL FOREGR
        CALL PREFPO ( X1,X2,Y1,Y2 )
        I111 = WINOPE ( NAME,7 )
        CALL GETSIZ ( NX,NY )
        CALL ORTHO2 ( 0., NX*PIXEL, 0., NY*PIXEL )
        CALL CONCAV ( .TRUE. )
        facet=.false.
        indx=0
        NN = MAX (0.1*THICK/PIXEL, 1. )
        CALL LINEWI ( NN )
        DO  555  I=1,256
  555     PXY(3,I) = 0.
        IPL = GETPLA ()
C        NCOLO = 2**IPL
        NCOLO = 256
        colorr = GETCOL()
        CALL COLOR(0)
        CALL CLEAR
        CALL COLOR(colorr)
c        CALL QDEVIC (101)
c        CALL QDEVIC (102)
c        CALL QDEVIC (103)
         ITYP=0
         CALL DEFLIN ( 1, 10+16*10+256*10+4096*10)
         CALL DEFLIN ( 2, 12+16*12+256*12+4096*12)
         CALL DEFLIN ( 3, 7+16*12+256*9+4096*7)
         CALL DEFLIN ( 4, 7+16*3+256*7+4096*3)
         CALL SETLIN ( ityp)
      ENDIF
      rtaille=0.5
      sens=0.
      jeux=0
      ctx=0.
      cty=0.
      RETURN
 
    2 CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      IF (I3.GE.0) THEN
         colorr=min(i3,ncolo-1)
         CALL COLOR (colorr)
      ENDIF
      RETURN
 
    3 CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF(V1(1).GE.0..AND.V1(1).NE.THICK)THEN
        THICK=V1(1)
C       EPAISSEUR DU TRAIT
        NN = MAX (0.1*THICK/PIXEL, 1. )
        CALL LINEWI ( NN )
      ENDIF
      IF(I1.NE.ITYP)THEN
        ITYP=I1
        IF(ITYP.GE.0)THEN
C          TYPE DU TRAIT POINTILLE TIRETE MIXTE
          CALL SETLIN ( MOD(ITYP,4) )
        ENDIF
      ENDIF
      RETURN
 
    4 CONTINUE
C    LIGNE
C     V1,V2  EXTREMITEES DE LA LIGNE (REAL)
      IF(ITYP.LT.0)RETURN
      IF ( facet) THEN
         IF(indx.EQ.0)THEN
           indx=1
           PXY(1,indx) = V1(1)
           PXY(2,indx) = V1(2)
         endif
         if(indx.lt.256)then
           if(pxy(1,indx).ne.v2(1).or.pxy(2,indx).ne.v2(2))then
             indx = indx+1
             PXY(1,indx) = V2(1)
             PXY(2,indx) = V2(2)
           endif
         endif
      else
        CALL MOVE2 ( V1(1), V1(2) )
        CALL DRAW2 ( V2(1), V2(2) )
      endif
      RETURN
 
    5 CONTINUE
C     TEXTE
C     I1=NOMBRE DE CARACS
C     V1=POSITION DU TEXTE
C     STRING=TEXT
      IF (I1.LE.0) RETURN
      IF ( I1.EQ.1 ) THEN
        if(zcentr(string(1:1),v1(1),v1(2),rtaille,drwlin).eq.1)then
          return
        endif
      ENDIF
      call zsftxt(string,i1,v1(1),v1(2),sens,ctx,cty,rtaille)
cx      CALL CMOV2 ( V1(1), V1(2) )
cx      CALL CHARST ( STRING, I1 )
C      CALL FMPRST(STRING(1:I1))
      RETURN
 
    6 CONTINUE
C     DEBUT AS
C     I1=NOM
      RETURN
    7 CONTINUE
C     FIN AS
      RETURN
 
    8 CONTINUE
C     CARACTERISTIQUE DE TRACE DU TEXTE
C     V1(1)=TAILLE DU TEXTE EN CENTIMETRES
C     V2(1)=SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C     I1=JEUX (POLICE)
C
      rtaille=v1(1)
      sens=v2(1)
      jeux=MOD ( I1,18 ) + 1
cx      FONT(1:ISORTE(jeux)) = SORTE(jeux)
cx      CALL FMFIND ( FONT(1:ISORTE(jeux)) )
cx      ITAILLE = rtaille / PIXEL
cx      ITAILLE = MAX ( ITAILLE, 9 )
cx      TAILLE = DBLE ( ITAILLE )
cx      CALL FMSCAL ( TAILLE )
cx      angle = 90.d00 * sens
cx      CALL FMROTA ( angle )
cx      CALL FMSETF
      RETURN
 
    9 CONTINUE
C     DEBUT DE FACETTE
c      ICONT = i1
      ICONT = 0
      facet = .true.
      indx = 0
      RETURN
 
   10 CONTINUE
C     FIN DE FACETTE
      if(facet)then
1010    continue
        if(indx.ge.3)then
          if(pxy(1,1).eq.pxy(1,indx).and.pxy(2,1).eq.pxy(2,indx))then
            indx=indx-1
            goto 1010
          endif
          IF ( ICONT.EQ.1 ) THEN
            CALL POLY ( indx, PXY )
          ELSE
            CALL POLF ( indx, PXY )
          ENDIF
        endif
        facet =.false.
      endif
      RETURN
 
   11 CONTINUE
C     CLEAN DE L'ECRAN
      CALL RESHAP
      CALL COLOR(0)
      CALL CLEAR
      CALL COLOR(colorr)
      RETURN
 
   12 CONTINUE
C     DISPLAY DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
   13 CONTINUE
C     OPEN DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
   14 CONTINUE
C     CLOSE
      RETURN
   15 CONTINUE
C     KILL DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
   16 CONTINUE
C     REMOVE DU SEGMENT
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
   17 CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO = TAILLE DE L'ECRAN EN CENTIMETRES   (XMIN,XMAX,YMIN,YMAX)
c      CALL GETSIZ ( NX,NY )
      V1(1) = 0
      V1(2) = NX*PIXEL
      V1(3) = 0
      V1(4) = NY*PIXEL
      RETURN
C
   18 CONTINUE
C     TESTE SI LE SEGMENT EXISTE
C     ICH=NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C     RENVOIE DANS I2 :
C            0 SI NOM EXISTE
C            #0 SI NOM N'EXISTE PAS
      RETURN
C
   19 CONTINUE
C     RENVOIE LE NOM DU SEGMENT SUIVANT
C     EN ENTREE:
C       I1=1 INITIALISATION DE LA RECHERCHE DES NOMS
C       I1=0 NOM SUIVANT
C     EN SORTIE:
C       I2=0 SI LA CLE SUIVANTE  XISTE
C       I2=1 S'IL N|Y A PLUS DE CLE
C       ICH(1)..(3) =NOM DE LA CLE
      RETURN
   20 CONTINUE
C     UPDATE DES MODIFICATIONS
      RETURN
 
   21 CONTINUE
C     FIN DU GRAPHIQUE:  FERMETURE FICHIER
      CALL WINCLO(I111)
      IAPPEL = 0
C      CALL GEXIT
      RETURN
C
   22 CONTINUE
C     STEREO  INPUT:I1=1 (ON) I1=0 (OFF)
C             OUTPUT: I2=0 OK ON FAIT LA STEREO
C                     I2-=0 ON NE PEUT PAS FAIRE
      I2 = 1
      RETURN
 
   23 CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
      CALL GETMCO ( colorr, RED, GREEN, BLUE )
      V1(1) = FLOAT ( RED ) /255.
      V2(1) = FLOAT ( GREEN ) /255.
      V3(1) = FLOAT ( BLUE ) /255.
      RETURN
 
   24 CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
      call getmcolors(0,ncolo-1,rouge,vert,bleu)
      DPROV = 4.
      DO  100  I=0,NCOLO-1
c         CALL GETMCO ( I, RED, GREEN, BLUE )
         RR = FLOAT ( rouge(i) ) /255.
         GG = FLOAT ( vert(i) ) /255.
         BB = FLOAT ( bleu(i) ) /255.
         DPROV2 = sqrt((V1(1)-RR)**2+(V2(1)-GG)**2+(V3(1)-BB)**2)
         IF ( DPROV2.LT.DPROV )  THEN
            DPROV = DPROV2
            colorr = I
         ENDIF
  100 CONTINUE
      CALL COLOR(colorr)
      RETURN
 
   25 CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
      I1 = NCOLO
      RETURN
 
   26 CONTINUE
C     SETTBC: IN:
C              V1(1:),V2(1:),V3(1:),I1,I2
C             OUT:
C              I3
C             FORCE V1(1:),V2(1:),V3(1:) [0..1] DANS LA TABLE DE COULEUR
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3#0
      call getmcolors(0,ncolo-1,rouge,vert,bleu)
      K=0
      DO  126  I=I1,I2
         K=K+1
         if(i.gt.0.and.i.lt.ncolo)then
           rouge(i) = NINT ( V1(K)*255. )
           vert(i)  = NINT ( V2(K)*255. )
           bleu(i)  = NINT ( V3(K)*255. )
         endif
cx         CALL MAPCOL ( I, IR, IG, IB )
  126 CONTINUE
      call mapcolors(0,ncolo-1,rouge,vert,bleu)
      I3 = 0
      RETURN
 
   27 CONTINUE
C     INQTBC: IN:
C               I1,I2
C             OUT
C               V1(1:),V2(1:),V3(1:)
C             RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             ON RENVOIE I2-I1+1 VALEURS
C             REMARQUE: POUR I1=0 ON A LA COULEUR DU FOND
      K=0
      call getmcolors(0,ncolo-1,rouge,vert,bleu)
      DO  127  I=I1,I2
cx         CALL GETMCO ( I, RED, GREEN, BLUE )
         K=K+1
         if(i.gt.0.and.i.lt.ncolo)then
           V1(K) = FLOAT ( rouge(i) ) /255.
           V2(K) = FLOAT ( vert(i)  ) /255.
           V3(K) = FLOAT ( bleu(i)  ) /255.
         endif
  127 CONTINUE
      RETURN
 
   28 CONTINUE
C --------  CLIP HARD ------------
c      i1 =0 pas de clipping hard
c      i1 =1        clipping hard
      IF ( I1.EQ.1 ) THEN
        IL = NINT ( V1(1)/PIXEL )
        IR = NINT ( V1(2)/PIXEL )
        IB = NINT ( V1(3)/PIXEL )
        IT = NINT ( V1(4)/PIXEL )
      else
        IL=0
        IR=NX
        IB=0
        IT=NY
      ENDIF
      CALL SCRMAS ( IL, IR, IB, IT )
      RETURN
 
   29 CONTINUE
C     INQFAC: I1=0 SI EFFACEMENT SELECTIF
      I1 = 0
      RETURN
 
   30 CONTINUE
C     INQCUR: I1=0 SI EXISTE DES ENTREES
      I1 = 0
      RETURN
 
   31 CONTINUE
c     INQMQT: I1=0 SI QUALITEE MAX DU TEXT EST HARD_WARE
C                        (LE TEXT SOFT EST PLUS MAUVAIS QUE LE HARD )
C             I1=1 SI QUALITEE MAX DU TEXT EST SOFT_WARE
      I1 = 1
      RETURN
 
   32 CONTINUE
C     CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
      ctx=v1(1)
      cty=v1(2)
      RETURN
 
   33 CONTINUE
C      INQUIRE DU NOMBRE MAXI DE SEGMENTS GERES---------- ( S.P. INQSGM)
C         OUT: I1=NOMBRE MAXI DE SEGMENTS GERES ( 0= AUCUN )
C     SI I1 >0 CELA SIGNIFIE QUE L'ON GERE CORRECTEMENT TOUTES LES INSTR
C                                                       ======
C                   12   DSPLAY
C                   13   OPENG
C                   14   CLOSEG
C                   15   KILL
C                   16   REMOVG
C                   18   INQEXS
C                   19   INQNXS
      I1 = 0
      RETURN
 
   34 CONTINUE
C     INQNCO : RENVOIE DANS I1 LE NUMERO DE LA COULEUR COURANTE
      I1 = colorr
      RETURN
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 , I2 = CHOIX COULEUR/NB)
      CALL HRDCPS
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
C----------------------------------------------------------------------
      subroutine drwlin(x1,y1,x2,y2)
        CALL MOVE2 ( x1,y1)
        CALL DRAW2 ( x2,y2)
      end
