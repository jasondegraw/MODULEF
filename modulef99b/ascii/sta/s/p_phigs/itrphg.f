      SUBROUTINE ITRPHG(INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING)
      REAL T1(*),T2(*),T3(*)
      INTEGER IT1(*),IT2(*),IT3(*),INSTRU
      CHARACTER*(*) STRING
 
C     PHIGSAPOLLO EN ENTREE
C
c     pour APOLLO
      include '/sys/ins/phigs.ins.ftn'
c     pour IBM6000
c      include '/usr/include/phigs.fortran'
 
CY      include '/usr/include/phigs/phigs77.h'
      include  'key_board.ins'
 
      SAVE
C
      INTEGER TYPE(2),NBRES,IX1,IY1,COUNT,PMAX,IX,IY,IZERO(2)
      INTEGER IUN(2)
      CHARACTER*1 IC
      REAL V1(2),V2(2),COEF,EPAIS(2),X,Y,X1,Y1
      REAL POS(2),ZERO(2)
      CHARACTER*256 BUF
c     defini les 3 caracteres rendus  par les 3 boutons de la souris
      character*1 mouse(3)
 
C      DECLARATIONS RELATIVES AU DATA RECORD
      INTEGER MLDR,ERRIND,MODE,ESW,TNR
      INTEGER WKID, TUS, FLAGS(6), VTYPE
      INTEGER DEVNO, ISTAT, ICL, I, IVIEWI, INIPOS
      INTEGER CHNR, STATUS, IDUM, STAT, ITNR
      INTEGER LC1, LC2, LC3, LC4, CH2
      REAL    RWINDO(4), CWINDO(4), RVIEWP(4), CVIEWP(4), TIMEOUT
 
      INTEGER PET
      REAL EAREA(4),IPX,IPY
      INTEGER LDR
      PARAMETER   (MLDR = 10)
      CHARACTER*80 DATREC(MLDR)
      external getphigs
C
      DATA ZERO/0.,0./,IZERO/0,0/,IUN/1,1/,WKID/1/,IVIEWI/1/,VTYPE/1/
      DATA LC1/1/ , LC2/2/ , LC3/3/ , LC4/4/ , CH2/2/ , TIMEOUT/0./
CY      DATA LC1/1/ , LC2/2/ , LC3/3/ , LC4/4/ , CH2/11/ , TIMEOUT/600./
C
C  TOUTES LES COORDONNES RENDUES PAR CETTE SUBROUTINE SONT
C  EN CENTIMETRES
C
      GOTO(1,2,3,4,5,6,7,8,9),INSTRU
      if(instru.lt.0)then
        if(    instru.eq.-1)then
          call wchari(i1,'PHIGS      (avec entrees possibles)')
          return
        elseif(instru.eq.-2)then
          mouse(1)=char(251)
          mouse(2)=char(252)
          mouse(3)=char(253)
          it2(1)=ichar(mouse(1))
          it2(2)=ichar(mouse(2))
          it2(3)=ichar(mouse(3))
          l=1
          call rchars('  caractere rendu par le bouton 1 de la souris'
     +           ,mouse(1),l)
          it2(1)=ichar(mouse(1))
          call rchars('  caractere rendu par le bouton 2 de la souris'
     +           ,mouse(2),l)
          it2(2)=ichar(mouse(2))
          call rchars('  caractere rendu par le bouton 3 de la souris'
     +           ,mouse(3),l)
          it2(3)=ichar(mouse(3))
          return
        elseif(instru.eq.-3)then
          mouse(1)=char(251)
          mouse(2)=char(252)
          mouse(3)=char(253)
          it2(1)=ichar(mouse(1))
          it2(2)=ichar(mouse(2))
          it2(3)=ichar(mouse(3))
          return
        endif
      endif
      PRINT*,'ITRPHG: CODOP INCONNU',INSTRU
      RETURN
 
    1 CONTINUE
C     INIT DU PERIF D'ENTREE
C     IT1= NUMERO DU PERIPHERIQUE
      PRINT*,'INITIALISATION DE ITRPHG APOLLO'
      mouse(1)=char(it2(2))
      mouse(2)=char(it2(3))
      mouse(3)=char(it2(4))
 
c     valeurs des touches pour appollo
      bs=char(8)
      cr=char(13)
      lf=char(10)
      del=char(127)
      mark=char(129)
      line_del=char(130)
      char_del=char(131)
      marg_left=char(132)
      cmd=char(133)
      marg_right=char(134)
      pad_left=char(135)
      curs_down=char(136)
      pad_right=char(137)
      curs_left=char(138)
      next_window=char(139)
      curs_right=char(140)
      pad_up=char(141)
      curs_up=char(142)
      pad_down=char(143)
      pop=char(144)
      again=char(145)
      exit=char(148)
      back_space=char(149)
      return=char(150)
      funct1=char(192)
      funct2=char(193)
      funct3=char(194)
      funct4=char(195)
      funct5=char(196)
      funct6=char(197)
      funct7=char(198)
      funct8=char(199)
      funct9=char(200)
      shell=char(205)
      copy=char(232)
      tpast=char(233)
      grow=char(234)
      hold=char(235)
      cut=char(236)
      undo=char(237)
      move=char(238)
      help=char(239)
      redraw=char(254)
      resize=char(255)
 
      CALL PQWKT(WKID, ERRIND, TUS, RWINDO, CWINDO, RVIEWP, CVIEWP)
      CALL PSVTIP(1,1,0,PHIGHR)
      CALL PQLCS(WKID,LC1,VTYPE,MLDR,ERRIND,MODE,ESW,
     *TNR,IPX,IPY,PET,EAREA,LDR,DATREC)
      PET = 2
      CALL PINLC(WKID,LC1,IVIEWI,IPX,IPY,PET,RVIEWP(1),RVIEWP(2),
     .           RVIEWP(3),RVIEWP(4),LDR,DATREC)
      CALL PINLC(WKID,LC2,IVIEWI,IPX,IPY,PET,RVIEWP(1),RVIEWP(2),
     .           RVIEWP(3),RVIEWP(4),LDR,DATREC)
      CALL PINLC(WKID,LC3,IVIEWI,IPX,IPY,PET,RVIEWP(1),RVIEWP(2),
     .           RVIEWP(3),RVIEWP(4),LDR,DATREC)
      CALL PINLC(WKID,LC4,IVIEWI,IPX,IPY,PET,RVIEWP(1),RVIEWP(2),
     .           RVIEWP(3),RVIEWP(4),LDR,DATREC)
      COEF=30./40.
      LDR=1
      TYPE(1)=0
      RETURN
 
    2 CONTINUE
C     GETXY
      CALL PQLCS(WKID,LC1,VTYPE,MLDR,ERRIND,MODE,ESW,
     *TNR,IPX,IPY,PET,EAREA,LDR,DATREC)
C     RENVOIE  T1(1)=X C.M. , T2(1)=Y C.M.
      CALL PERPHG(20,ZERO,ZERO,ZERO,IUN,IZERO,IZERO,IT2,' ')
      CALL PRQLC(WKID,LC1,ISTAT,ITNR,X,Y)
      T1(1) = X
      T2(1) = Y
      return
 
    3 CONTINUE
C     GETXYC
C     RENVOIE  T1(1)=X C.M. , T2(1)=Y C.M. , STRING = LE CARACTERE ENTRE
C     AVEC X,Y
      call getphigs(t1(1),t2(1),string(1:1),mouse,3)
      RETURN
 
    4 CONTINUE
C     STROKE (EDITION D'UNE LIGNE BRISEE)
C     EN ENTREE
C        IT1(1)= NOMBRE MAXIMUM DE POINTS A RENTRER
C        IT1(2)= CONTRAINTE
C           IT1(2)=0  PAS DE CONTRAINTES
C           IT1(2)=1 DEUX POINTS SUCCESSIFS DE LA COURBE ENTREE SONT
C                    SEPARES AU MIN PAR T3(1) C.M. ET AU MAX PAR T3(2) C
C     EN SORTIE
C     IT2(1)= NOMBRE DE POINTS EFFECTIVEMENT RENTRES
C        T1 = TABLEAU DES X EN C.M.
C        T2 = TABLEAU DES Y EN C.M.
C
C     UTILISATION DE STROKE
C     POUR ENTRER UN POINT:TAPEZ  I
C     POUR ENTRER LE DERNIER POINT QUE VOUS DESIREZ ENTRER:TAPER F
C     POUR ANNULER TOUS LES POINTS ENTRES:TAPEZ R
C     POUR ANNULER LE DERNIER POINT ENTRE:TAPEZ A
C     POUR ENTRER UN POINT ET SAVOIR COMBIEN SONT ENTRE:TAPEZ T
C     POUR ENTRER UN POINT ET CHANGER LE TYPE DE LIGNES TRACES TAPEZ C
C     POUR CHANGER L'EPAISSEUR DES TRAITS TAPEZ  E
C     REMARQUE:AU FUR ET A MESURE QUE LES POINTS SONT ENTRES,ILS SONT JO
C
C
      call zstrok(t1,t2,t3,it1,it2,getphigs,mouse,3)
 
    5 CONTINUE
C      PRINT*,'ITRPGH:GETEXT'
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte non editable a imprimer
c       it1(1)=nombre de caracteres du texte non editable a imprimer
c       it2(1)=nombre de caracteres maxi a entrer
c       it3(1)=nombre de caracteres du texte editable initial
c       string(it1(1)+1:it1(1)+it3(1))=texte editable initial
c     en sortie
c       t3(1),t3(2)=x,y de la fin du texte entre
c       it3(1)=nombre de caracteres entres
c       string(it1(1)+1:it1(1)+it3(1))=texte entre
 
       call zgtext(t1,t2,t3,it1,it2,it3,string,getphigs,mouse,3)
      RETURN
 
    6 CONTINUE
C      PRINT*,'ITRPHG:GETNUM'
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte a imprimer
c       it1(1)=nombre de caracteres du texte a imprimer
c       it2(1)=type du nombre a entrer ( 0 entier, 1 reel, 2 booleen)
c       it2(2)= contrainte
c                 0=pas de contrainte
c                 1 contraintes min et max sur les nombres
c                    les contraintes se trouvent dans:
c                   it3(1)=min, it3(2)=max pour entiers
c                   t3(1) =min, t3(2) =max pour les reels
c
c     en sortie
c       suivant le type:
c       it3(3)= nombre entier ou booleen (0=true, 1=false)
c        t3(3)= nombre reel
c       si l'utilisateur tape (rc) on ne modifie pas les variables en
c       out
 
       call zgnum(t1,t2,t3,it1,it2,it3,string,getphigs,mouse,3)
      RETURN
 
    7 CONTINUE
C     GETHIT
C      OUT:
C         IT1(1)= NUMERO DU SEGMENT DESIGNE
C         IT1(2)= VALEUR ASSOCIEE AUX COMPOSANTES ELEMENTAIRES DESIGNES
C                     ( VALEUR DONNEE PAR DEBAS(*)  SINON -1 )
        PRINT*,'GETNUM DE ITRPHG (APOLLO) NON IMPLEMENTE!'
        IT1(1)=-1
        IT1(2)=-1
      RETURN
 
    8 CONTINUE
C     OUT : TAILLE DE LA TABLETTE  EN C.M. DANS T1
      T1(1)=RVIEWP(1)/30.
      T1(2)=RVIEWP(2)/30.
      T1(3)=RVIEWP(3)/30.
      T1(4)=RVIEWP(4)/30.
      return
 
9     continue
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches ou 0 si code
c       indefini
      it1(1)=3
      do i=1,it1(1)
        it2(i)=ichar(mouse(i))
      enddo
      return
      END
