      subroutine scan0(type)
      integer type
c       scanner de niveau 0 (designation), renvoie type=vlmenu
      save
c
      include 'emc2_commons.ins'
ccc      include 'key_board.ins'
      character*1 resize,redraw

      external init2
      logical init2
c
      real aa,bb,cc,dd
c      flip_flop calculette  0=numerique, 1=fonctions
       integer flipc
      integer i,j,k,numn,icha1
      character*130 buf,char1*1,txmn*16,txcs*16
      integer esc
      parameter (esc=27)
       include 'emc2_abrev.ins'                                         #FR
C      include 'emc2_abrev_gb.ins'                                      #GB
c
      data flipc/0/
 
c      print*,'......... scan0 .........'
      redraw=char(254)
      resize=char(255)
1001  continue
      if(ptintr.ne.0)then
        read(interp(ptintr),*,end=1000,err=1009)txmn,txcs,x,y
        xdesig=x
        ydesig=y
       if(txmn.eq.'ECRAN           ')then
          vlmenu=coord
          type=vlmenu
        else
          do 999 numenu=1,mxmenu
            if(acmenu(numenu).and.txmenu(numenu).eq.txmn)then
              do 998 nucase=1,tmxm
                if(     flcase(nucase,numenu)
     +             .and.txcase(nucase,numenu).eq.txcs)
     +          then
                  vlmenu=vcase(nucase,numenu)
                  type=vlmenu
c                  print*,'scan0:interp:numenu=',numenu,' nucase=',nucas
c                 si pop flip flop calculette
                  if(    numenu.eq.mxmenu-1  .and.nucase.eq.18
     +               .or.numenu.eq.mxmenu.and.nucase.eq.32)then
c                    print*,'scan0: flip_flop_calculette',flipc
                    call flipq(flipc)
c                   on re scan
                    goto 1001
                  else
c                   cas normal
                    return
                  endif
                endif
998           continue
c              print*,txcs,':case inconnue dans le menu:',txmn
              call scrtch(txcs // ':CASE INCONNUE DU MENU:' // txmn)
              goto 1001
             endif
999       continue
          print*,'MENU INCONNU:',txmn
          call scrtch('MENU INCONNU:' // txmn)
          goto 1001
        endif
        return
 
1009    continue
        print*,'err dans le read a l''interpretation'
        call scrtch('err dans le read a l''interpretation')
 
1000    continue
c       end of file a l'interpretation
c        print*,'fin interpration au niveau:',ptintr
        close(interp(ptintr))
        ptintr=ptintr-1
        call scrtch('FIN DE INTERPRETATION')
        if(ptintr.eq.0)then
c         demarquage de la case
          call menumk(3,11,unmark)
        endif
        fliflo=.true.
        goto 1001
      endif
 
 
10    continue
      if(fliflo) then
        call getxyc(x,y,char1)
        xdesig=x
        ydesig=y
        fliflo = .false.  
        icha1=ichar(char1)
c        print *,' getxyc :',x,y,'"',char1,'" icha1=',icha1
        if(char1.eq.resize) then
          print*,'EMC2  SCAN0 resize'
          if(init2(1)) then
c         on ne retrace pas parce que on va recevoir un redraw 
c         tout de suite apres 
c          --- on rescan ----
          endif
          goto 10
        elseif(char1.eq.redraw) then
          print*,'EMC2 SCAN0  redraw'
           call clean
           call afmenu(0)
           call masqu2(masque(1),masque(2),masque(3),masque(4))
           call affich
           call afetat
           call afcalc
c          fenetre et masque d'entree du curseur
           call fentri(ecran(1),ecran(2),ecran(3),ecran(4))
           call masqui(ecran(1),ecran(2),ecran(3),ecran(4))
           fliflo = .true. 
c          --- on rescan ----
           goto 10
        elseif(icha1.eq.esc) then
          call getxyc(x,y,char1)
          xdesig=x
          ydesig=y
          icha1=ichar(char1)
          if(icha1.le.127)then
            icha1 = esctyp(icha1)
          else
            icha1=0
          endif
        elseif(icha1.le.127)then
         icha1 = chatyp(icha1)
        else
         icha1=0
        endif
      else
       icha1 = 0
      endif
c  --- la fenetre a changer de taille on reachiffe  
      if(init2(1)) then
       call clean
       call afmenu(0)
       call masqu2(masque(1),masque(2),masque(3),masque(4))
       call affich
       call afetat
       call afcalc
c      fenetre et masque d'entree du curseur
       call fentri(ecran(1),ecran(2),ecran(3),ecran(4))
       call masqui(ecran(1),ecran(2),ecran(3),ecran(4))
       fliflo = .true. 
c  --- on rescan ----
       goto 10
      endif
      if(icha1.eq.0) then
        fliflo = .true.
c       est on dans un menu?
        do 1 numn=1,mxmenu
          if(acmenu(numn))then
c           menu actif
            if(x.ge.fmenu(1,numn).and.x.le.fmenu(2,numn).and.
     +         y.ge.fmenu(3,numn).and.y.le.fmenu(4,numn))then
c             on est dans fenetre du menu k
              x=(x-fmenu(1,numn)) * cmenu(2,numn)/
     +          (fmenu(2,numn)-fmenu(1,numn))
              y=(fmenu(4,numn)-y) * cmenu(1,numn)/
     +          (fmenu(4,numn)-fmenu(3,numn))
              xdesig=x
              ydesig=y
              j=x+1
              i=y+1
              k=j+(i-1)*cmenu(2,numn)
              if(.not.flcase(k,numn))then
                write(buf,888)numn,k
888             format('VOUS AVEZ POINTE SUR UNE CASE INACTIVE DU'
     +           ,' MENU',i3,' CASE=',i2,' RECOMMENCEZ!')
                call scrtch(buf)
                goto 10
              endif
              vlmenu=vcase(k,numn)
              type=vlmenu
              numenu=numn
              nucase=k
c              print*,'scan0:vous avez pointer le menu:',txcase(k,numn)
c     +            ,'=',vlmenu,'. scan0 retourne:',type,x,y
c              print*,'scan0:numenu=',numenu,' nucase=',nucase
c             raz de la ligne de scratch
              if(scrtc)call scrtch(' ')
              if(trace.ne.0)then
                call wtrace
              endif
c             si pop flip flop calculette
              if(    numenu.eq.mxmenu-1  .and.nucase.eq.18
     +           .or.numenu.eq.mxmenu.and.nucase.eq.32)then
                call flipq(flipc)
c               on re scan
                goto 10
              else
c               cas normal
                return
              endif
            endif
          endif
1       continue
c       est on dans la fenetre de travail?
        if(x.ge.fentre(1).and.x.le.fentre(2).and.
     +     y.ge.fentre(3).and.y.le.fentre(4))then
c         on est dans fentre
          vlmenu=coord
          type=vlmenu
          aa=(fentre(1)-fentre(2))/(masque(1)-masque(2))
          bb=fentre(1)-masque(1)*aa
          cc=(fentre(3)-fentre(4))/(masque(3)-masque(4))
          dd=fentre(3)-masque(3)*cc
          x=(x-bb)/aa
          y=(y-dd)/cc
          xdesig=x
          ydesig=y
        else
c         pointe errone
           call scrtch(
     +       'VOUS AVEZ POINTE SUR RIEN, RECOMMENCEZ ET VISEZ JUSTE!')  #FR
C    +       'YOU PICK NOTHING, RETRY !' )                              #GB
c          print*,'x=',x,' y=',y,' fentre=',fentre
c          print*,'ecran=',ecran
          goto 10
        endif
      else
        type = icha1
        do 100 numn=1,mxmenu
         if(acmenu(numn))then
c          menu actif
           do  99 k=1,tmxm
            if(type.eq.vcase(k,numn)) then
              vlmenu=vcase(k,numn)
              numenu=numn
              nucase=k
c              print*,'vous activez le menu:',txcase(k,numn)
c     +            ,'=',vlmenu,'. scan0 retourne:',type
c             raz de la ligne de scratch
              if(scrtc)call scrtch(' ')
c             si on n'est pas dans la fenetre et si
c              on ne designe pas un element (numero de menu p ... spl et
c              on ne se sert pas de x,y
c              print *,' fliflo avant =',fliflo
              fliflo = fliflo
     +            .or.x.lt.fentre(1).or.x.gt.fentre(2)
     +            .or.y.lt.fentre(3).or.y.gt.fentre(4)
     +            .or.type.lt.p
     +            .or.type.gt.ptabl
     +            .or.type.eq.nu
c              print *,' fliflo apres =',fliflo,x,y,type,fentre
              if(trace.ne.0)then
               call wtrace
              endif
c              print*,'scan0:numenu=',numenu,' nucase=',nucase
c             si pop flip flop calculette
              if(    numenu.eq.mxmenu-1  .and.nucase.eq.18
     +           .or.numenu.eq.mxmenu.and.nucase.eq.32)then
                call flipq(flipc)
c               on re scan
                goto 10
              else
c               cas normal
                return
              endif
            endif
99         continue
         endif
100     continue
        goto 10
      endif
c      print*,'scan0 retourne:',type,' x=',x,' y=',y,' fliflo=',fliflo
c     raz de la ligne de scratch
      if(scrtc)call scrtch(' ')
 
      if(trace.ne.0)then
        call wtrace
      endif
      end
