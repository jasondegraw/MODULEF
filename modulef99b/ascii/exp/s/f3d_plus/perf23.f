      SUBROUTINE PERF23(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
C
      SAVE
C
      CHARACTER *(*)STRING
      REAL V1(4),V2(4),V3(4)
      INTEGER ICH(100),ICODOP,I1,I2,I3
C
C
      COMMON/F3DVRT/DIMENS
      INTEGER DIMENS
C     DIMENS=NOMBRE DE DIMENTIONS DE L'ESPACE
C
C     NOM FICHIER
      CHARACTER*80 NAMFIL
C     ETIQUETTE LOGIQUE
      INTEGER ETIQ
c      PARAMETER(ETIQ=6)
 
 
C     EXTREMUMS  XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX
      REAL EXTREM(6)
      LOGICAL FOPEN,BOOL
C
      REAL XINF
      INTEGER TYPE,I,J,K,L,INSTRU,IOS
      REAL EPAIS
C
C
      DATA XINF/1.E+30/
      
C
C     FICHIER EN SORTIE
      INSTRU=IABS(ICODOP)
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22
     +     ,23,24,25,26,27,28,29,30,31),INSTRU
       PRINT*,'ERREUR PERF23 PERIF VIRTUEL. CODOP INCONNU',ICODOP
      return
C
1     CONTINUE
C     INITIALISATION
C     DANS UN FICHIER SUR DISQUE ON A:
C     LE PREMIER MOT DONNE LE NOMBRE DE DIMENTIONS
C          ICI C'EST  3
C     EN SUITE ON A :
C     XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX EN FLOTTANT
C     LES DATA COMMENCENT AU MOT SUIVANT

      PRINT*,'INITIALISATION DE PERF23'
      IF(ETIQ.NE.6)THEN
        FOPEN=.FALSE.
      ELSE
        FOPEN=.TRUE.
      ENDIF
C     PREFIXE DES FICHIERS
      NAMFIL(1:8)='F3D_FILE'
      RETURN
C
2     CONTINUE
C     CARACTERISTIQUES GRAPHIQUES
C     I1=INTENSITEE
C     I2=CLIGNOTEMENT
C     I3=COULEUR
      IF(.NOT.FOPEN)GOTO 1000
      WRITE(ETIQ,'(''CALL LIGH3('',I3,2('','',I3),'')'' )')I1,I2,I3
      RETURN
C
3     CONTINUE
C     TYPE TRACE DES LIGNES
C     I1=TYPE TRACE
C     V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
      IF(.NOT.FOPEN)GOTO 1000
      IF(I1.NE.TYPE)THEN
        TYPE=I1
        WRITE(ETIQ,'(''CALL DRAW3('',I3,'')'')')I1
      ENDIF
      IF(V1(1).NE.EPAIS)THEN
        EPAIS=V1(1)
        WRITE(ETIQ,'(''CALL THICK('',F8.3,'')'')')V1(1)
      ENDIF
      RETURN
C
4     CONTINUE
C    LIGNE
C     V1,V2  EXTREMITEES DE LA LIGNE (REAL)
      IF(.NOT.FOPEN)GOTO 1000
      IF(DIMENS.EQ.2)THEN
        WRITE(ETIQ,'(''CALL MOV2TO('',G13.6,'','',G13.6,'')'')')
     +    V1(1),V1(2)
        WRITE(ETIQ,'(''CALL LIN2TO('',G13.6,'','',G13.6,'')'')')
     +    V2(1),V2(2)
      ELSE
        WRITE(ETIQ,'(''CALL MOV3TO('',G13.6,2('','',G13.6),'')'')')
     +    V1(1),V1(2),V1(3)
        WRITE(ETIQ,'(''CALL LIN3TO('',G13.6,2('','',G13.6),'')'')')
     +    V2(1),V2(2),V2(3)
      ENDIF
C     MISE A JOUR DES EXTREMUMS EN MEMOIRE
      K=DIMENS*2
      L=1
      DO 41 I=1,K,2
        EXTREM(I)=MIN(EXTREM(I),V1(L),V2(L))
        EXTREM(I+1)=MAX(EXTREM(I+1),V1(L),V2(L))
        L=L+1
41    CONTINUE
      RETURN
C
5     CONTINUE
C     TEXTE
C     V1=POSITION DU TEXTE
C     I1=NOMBRE DE CARACS
C     ICH=TEXT
      IF(.NOT.FOPEN)GOTO 1000
      IF(DIMENS.EQ.2)THEN
        WRITE(ETIQ,'(''CALL TXT2D('''''',A,'''''','',I3,'','',G13.6
     +,'','',G13.6,'')'')')
     +       STRING(1:I1),I1,V1(1),V1(2)
      ELSE
      WRITE(ETIQ,'(''CALL TXT3D('''''',A,'''''','',I3,'','',G13.6,
     +2('','',G13.6),'')'')')
     +      STRING(1:I1),I1,V1(1),V1(2),V1(3)
      ENDIF
C     MISE A JOUR DES EXTREMUMS EN MEMOIRE
      K=DIMENS*2
      L=1
      DO 141 I=1,K,2
        EXTREM(I)=MIN(EXTREM(I),V1(L))
        EXTREM(I+1)=MAX(EXTREM(I+1),V1(L))
        L=L+1
141   CONTINUE
      RETURN
C
6     CONTINUE
C     DEBUT AS
C     I1=NOM
      IF(.NOT.FOPEN)GOTO 1000
      WRITE(ETIQ,'(''CALL DEBAS('',I3,'')'')') I1
      RETURN
C
7     CONTINUE
C     FIN AS
      IF(.NOT.FOPEN)GOTO 1000
      WRITE(ETIQ,'(''CALL FINAS'')')
      RETURN
C
8     CONTINUE
C     CARACTERISTIQUE DE TRACE DU TEXTE
C     V1(1)=TAILLE DU TEXTE EN CENTIMETRES
C     V2(1)=SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C     I1=JEUX
      IF(.NOT.FOPEN)GOTO 1000
      WRITE(ETIQ,'(''CALL DRW3TX('',2(G13.6,'',''),I3,'')'')')
     +         V1(1),V2(1),I1
      RETURN
C
9     CONTINUE
C     DEBUT DE FACETTE
      IF(.NOT.FOPEN)GOTO 1000
      WRITE(ETIQ,'(''CALL DEBFAC('',I3,'')'')') I1
      RETURN
C
10    CONTINUE
C     FIN DE FACETTE
      IF(.NOT.FOPEN)GOTO 1000
      WRITE(ETIQ,'(''CALL FINFAC'')') 
       RETURN
C
11    CONTINUE
C     CLEAN DE L'ECRAN
      WRITE(ETIQ,'(''CALL CLEAN'')') 
      RETURN
C
12    CONTINUE
C     DISPLAY DU FICHIER
C     ICH = NOM DU FICHIER ( ICH(1),ICH(2),ICH(3) )
      WRITE(ETIQ,'(''CALL DSPLAY('',I3,'')'')') ICH(1)
      RETURN
C
13    CONTINUE
C     OPEN DU FICHIER
C     ICH = NOM DU FICHIER ( ICH(1),ICH(2),ICH(3) )
      j=ABS(ICH(1))
      WRITE(NAMFIL(9:12),'(I3.3)')MIN(j,999)
      i=0
6789  continue
      i=i+1
      call GETUNF(etiq,NAMfil(1:12),namfil(13:16))
C
      IF(ETIQ.NE.6)THEN
        OPEN(ETIQ,FILE=NAMFIL(1:16),FORM='FORMATTED'
     +       , iostat=ios)
        if(ios.ne.0) then
          print *,'perf23:fatal erreur a l''ouverture du fichier'
          call error_$print(ios)
          if(i.lt.64)goto 6789
          stop 'On abandonne apres 64 essais infructueux'
        endif
      ENDIF
      FOPEN=.TRUE.
      RETURN

14    CONTINUE
C     CLOSE
C     ECRIT LES EXTREMUMS
      WRITE(ETIQ,'(''C '',I1,6('','',G13.6))')
     +DIMENS,EXTREM(1),EXTREM(2),EXTREM(3),EXTREM(4),EXTREM(5),EXTREM(6)
      IF(ETIQ.NE.6)THEN
        CLOSE(ETIQ)
        FOPEN=.FALSE.
      ENDIF
      RETURN
C
15    CONTINUE
C     KILL DU FICHIER
C     ICH = NOM DU FICHIER ( ICH(1),ICH(2),ICH(3) )
      FOPEN=.FALSE.
      WRITE(ETIQ,'(''CALL KILL('',I3,'')'')')ICH(1)
      RETURN
C
16    CONTINUE
C     REMOVE DU FICHIER
C     ICH = NOM DU FICHIER ( ICH(1),ICH(2),ICH(3) )
      WRITE(ETIQ,'(''CALL REMOVG('',I3,'')'')')ICH(1)
      RETURN
C
17    CONTINUE
C     RENVOIE LES VALEURS DU ONTO DANS V1
C     ONTO = TAILLE DE L'ECRAN EN CENTIMETRES   (XMIN,XMAX,YMIN,YMAX)
      V1(1)=-XINF
      V1(2)= XINF
      V1(3)=-XINF
      V1(4)= XINF
      RETURN
C
18    CONTINUE
C     TESTE SI LE FICHIER EXISTE
C     ICH = NOM DU FICHIER ( ICH(1),ICH(2),ICH(3) )
C     RENVOIE DANS I2 :
C            0 SI NOM EXISTE
C            #0 SI NOM N'EXISTE PAS
      I=ABS(ICH(1))
      IF(I.LE.9)THEN
        J=1
        WRITE(NAMFIL(9:10),'(I1)')I
      ELSEIF(I.LE.99)THEN
        J=2
        WRITE(NAMFIL(9:11),'(I2)')I
      ELSE
        J=3
        WRITE(NAMFIL(9:12),'(I3)')MIN(I,999)
      ENDIF
      INQUIRE (FILE=NAMFIL(1:8+J),EXIST=BOOL)
      IF(BOOL)THEN
        I2=0
      ELSE
        I2=1
      ENDIF
      RETURN
C
19    CONTINUE
C     RENVOIE LE NOM DU FICHIER SUIVANT
C     EN ENTREE:
C       I1=1 INITIALISATION DE LA RECHERCHE DES NOMS
C       I1=0 NOM SUIVANT
C     EN SORTIE:
C       I2=0 SI LA CLE SUIVANTE EXISTE
C       I2=1 S'IL N|Y A PLUS DE CLE
C       ICH(1)..(3) =NOM DE LA CLE
      I2=I1
      RETURN
C
20    CONTINUE
C     UPDATE DES MODIFICATIONS
C     MET LE DISQUE A JOUR
      RETURN
C
21    CONTINUE
C     FIN
      IF(FOPEN)GOTO 14
      RETURN
C
22    CONTINUE
C     STEREO  I1=1 (OUI) I1=0 (NON)
      J=I1
      IF(J.NE.0)THEN
        J=1
      ENDIF
      WRITE(ETIQ,'(''CALL STEREO('',I1,'')'')') J
      RETURN

23    CONTINUE
C      INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE R,V,B COURANT
       V1(1)=0.
       V2(1)=0.
       V3(1)=0.
       RETURN

24    CONTINUE
C     SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
      WRITE(ETIQ,'(''CALL SETCOL('',G13.6,2('','',G13.6),'')'')')
     +    V1(1),V2(1),V3(1)
      RETURN

25    CONTINUE
C     INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
       I1=0
      RETURN

26    CONTINUE
c     settbc: force v1(1:),v2(1:),v3(1:) [0...1] dans la table 
c             de couleur
c                   entre les indices i1 et i2 inclus
c             renvoie i3=0 si table modifiable sinon i3=-1
c             les indices i1 et i2 varient entre 0 et nbcolo-1
        print*,'perf23 table de couleur non modifiable'
       i3=1
      RETURN

27    CONTINUE
c     inqtbc: renvoie dans v1(1:),v2(1:),v3(1:) [0...1] 
c             la table de couleur courante entre les indices i1 et i2 
c             inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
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
      I1=1
      RETURN
C
1000  CONTINUE
      CALL BUG3D(6)
      RETURN
      END
