      subroutine outxx(ptbut,xcm,ycm,xr,yr,car,souris,desig,txto,ltxto)
      integer ptbut,ltxto
      real xcm,ycm,xr,yr
      character*1 car
      logical souris,desig
      character*(*) txto
c     gestion du clique d'un outxt pointe par ptbut
c     en in:
c       ptbut   = pointeur sur bouton
c       xcm,ycm = coordonnes de designation en cm.
c       xr,yr   = coordonnes de designation en relatif/ bouton
c         car   = caractere de designation
c                 interprete si (mark,copy,pad_up,pad_down,pad_left,pad_right)
c        souris = true si clique par la souris
c    en out:
c        desig  = true si designation sur outxt
c               = false si pas designation (mark,copy,pad_up,pad_down,pad_left,pad_right)
c        txto   = texte de la ligne de text cliquee ou copy ou mark de longueur ltxto
c        nuligg = numero de la ligne cliquee 
       include 'boutons.ins'
       include 'key_board.ins'
C ======================================================================
      real dx,dy,ddy,posx,posy,ddx
      integer i,j,colfnd,coltxt,l,numlig,pt
      character*12 num
      integer lnum,l1,l2
      logical markag     ! flag si on a marquer une ligne 
      integer lmark      ! numero de la ligne marquee 
      save lmark,markag
      data markag/.false./
       
      desig=.false.
      nuligg=0
      ltxto=0
      dx=xycm(2,ptbut)-xycm(1,ptbut)
      dy=xycm(4,ptbut)-xycm(3,ptbut)
      ddx= min(dx*rlift,szlift)   ! largeur ascenteur: le 1/10ieme de la touche ou 1cm.)
      if(souris)then
        if(xcm.ge.xycm(1,ptbut).and.xcm.le.xycm(1,ptbut)+ddx
     +   .and.ycm.ge.xycm(3,ptbut).and.ycm.le.xycm(4,ptbut) )then
c         on cliquer dans l'ascenceur, traitement du clique de l'ascenceur,
c          on se positionne a la ligne correspondant au clique
          j=pretxt(ptbut)
          do i=1,min(int(yr*memtxt(ptbut)),memtxt(ptbut)-nbline(ptbut) )     ! car yr position relative /bouton 
            if(j.ge.pttxt(ptbut)+memtxt(ptbut)-1)then
              j=pttxt(ptbut)
            elseif(llnum(j+1).ge.nbline(ptbut))then
              j=j+1
            endif
          enddo
          bastxt(ptbut)=j
          call afftxt(ptbut)
        else !clique dans le texte: vrais designation du bouton 
          desig=.true.
          ddy=dy/nbline(ptbut)  ! hauteur d'une ligne 
c         recherche de la ligne cliquee
          j=bastxt(ptbut)
cx          print*,'OUTXX: j=',j,' maxi=',int(yr*nbline(ptbut)) 
          do i=1,int(yr*nbline(ptbut))     ! car yr position relative /bouton 
cx            print*,'      i=',i,' j=',j,' llnum=',llnum(j)
cx     +           ,' test=',pttxt(ptbut)+memtxt(ptbut)-1
            if(j.ge.pttxt(ptbut)+memtxt(ptbut)-1)then
              j=pttxt(ptbut)
            else
              j=j+1
            endif
          enddo
          nuligg=llnum(j)
cx          print*,'       nuligg=',nuligg
c         on met dans txto le texte de la ligne cliquee
          ltxto=lligtx(j)
          if(ltxto.gt.0)then
            txto(1:ltxto)=ligtxt(j)(1:ltxto)
          endif
c         video inverse de la ligne
          call colbut(ptbut,colfnd,coltxt)
          numlig=int(yr*nbline(ptbut)) 
          posx=xycm(1,ptbut)+ddx+decalx
          posy=xycm(3,ptbut)+(numlig)*ddy+(intrlg-1.)*siztxt(ptbut)
          if(llnum(j).ne.0)then
c           la ligne en inverse
            call ligh3(-1,-1,coltxt)
            call thick(mince)
            call debfac(0)
              call drect(posx               , posy-decalx*siztxt(ptbut)
     +                ,dx-ddx-decalx         ,ddy)
            call finfac
            call ligh3(-1,-1,colfnd)
            call drw3tx(siztxt(ptbut),0.,0)
            call ctrtxt(0.,0.)
            if(appear(ptbut).eq.0)then ! avec le numero de ligne 
              call encod(dble(llnum(j)),0.1D0,num,lnum) !numero de la ligne
              l=litem(ptbut)+lnum+1+lligtx(j)      ! nombre total de caracteres
              l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
              call txtsrn(num(1:lnum)//' '//item(ptbut)(1:litem(ptbut)) 
     +           // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
            else ! sans le numero de ligne 
              l=litem(ptbut)+lligtx(j)      ! nombre total de caracteres
              l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
              call txtsrn(item(ptbut)(1:litem(ptbut)) 
     +           // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
            endif
          endif
        endif
      else ! si clique par un caracter
        ddy=dy/nbline(ptbut)  ! hauteur d'une ligne 
c       recherche de la ligne cliquee
        j=bastxt(ptbut)
        do i=1,int(yr*nbline(ptbut))     ! car yr position relative /bouton 
          if(j.ge.pttxt(ptbut)+memtxt(ptbut)-1)then
            j=pttxt(ptbut)
          else
            j=j+1
          endif
        enddo
        nuligg=llnum(j)
        if(car.eq.mark.or.car.eq.copy) then  ! video inverse sur la ligne 
c         on met dans txto le txto de la ligne cliquee
          ltxto=lligtx(j)
          if(ltxto.gt.0)then
            txto(1:ltxto)=ligtxt(j)(1:ltxto)
          endif
c         video inverse de la ligne
          call colbut(ptbut,colfnd,coltxt)
          numlig=int(yr*nbline(ptbut)) 
          posx=xycm(1,ptbut)+ddx+decalx
          posy=xycm(3,ptbut)+(numlig)*ddy+(intrlg-1.)*siztxt(ptbut)
          if(llnum(j).ne.0)then
c           la ligne en inverse
            call ligh3(-1,-1,coltxt)
            call thick(mince)
            call debfac(0)
              call drect(posx               , posy-decalx*siztxt(ptbut)
     +                ,dx-ddx-decalx         ,ddy)
            call finfac
            call ligh3(-1,-1,colfnd)
            call drw3tx(siztxt(ptbut),0.,0)
            call ctrtxt(0.,0.)
            if(appear(ptbut).eq.0)then ! avec le numero de ligne 
              call encod(dble(llnum(j)),0.1D0,num,lnum) !numero de la ligne
              l=litem(ptbut)+lnum+1+lligtx(j)      ! nombre total de caracteres
              l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
              call txtsrn(num(1:lnum)//' '//item(ptbut)(1:litem(ptbut)) 
     +           // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
            else ! sans le numero de ligne 
              l=litem(ptbut)+lligtx(j)      ! nombre total de caracteres
              l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
              call txtsrn(item(ptbut)(1:litem(ptbut)) 
     +           // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
            endif
          endif
        endif
        if(car.eq.mark)then     !mark de la ligne 
          markag=.true.
          lmark=j
        elseif(car.eq.copy)then ! copy:  met les lignes marquees dans le past buffer
          if(markag)then        ! elles sont entre l1 et l2 inclus 
            l1=min(j,lmark)
            l2=max(j,lmark)
          else
            l1=j
            l2=j
          endif
          ptpast =1
          nbpast =1 
          ligtxt(ptpast)=ligtxt(j)
          lligtx(ptpast)=lligtx(j)
          j=l2
1         continue
          if(j.ne.l1)then
            if(j-1.lt.pttxt(ptbut))then
              j=pttxt(ptbut)+memtxt(ptbut)-1
            else
              j=j-1
            endif
            if(nbpast.ge.mxpast)then
              ptpast=mod(ptpast,mxpast)+1    !adresse dans le past buffer de la derniere ligne ecrite 
              pt=ptpast
            else
              pt=mod(ptpast+nbpast-1,mxpast)+1
              nbpast=nbpast+1
            endif
            ligtxt(pt)=ligtxt(j)
            lligtx(pt)=lligtx(j)
            numlig=j-bastxt(ptbut)+1
            if(numlig.gt.0.and.llnum(j).ne.0)then
c             la ligne en inverse
              posx=xycm(1,ptbut)+ddx+decalx
              posy=xycm(3,ptbut)+numlig*ddy+(intrlg-1.)*siztxt(ptbut)
              if(posy+siztxt(ptbut).lt.xycm(4,ptbut))then
              call ligh3(-1,-1,coltxt)
              call thick(mince)
              call debfac(0)
                call drect(posx            , posy-decalx*siztxt(ptbut)
     +                ,dx-ddx-decalx       ,ddy)
              call finfac
              call ligh3(-1,-1,colfnd)
              call drw3tx(siztxt(ptbut),0.,0)
              call ctrtxt(0.,0.)
              if(appear(ptbut).eq.0)then ! avec le numero de ligne 
                call encod(dble(llnum(j)),0.1D0,num,lnum) !numero de la ligne
                l=litem(ptbut)+lnum+1+lligtx(j)      ! nombre total de caracteres
                l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
               call txtsrn(num(1:lnum)//' '//item(ptbut)(1:litem(ptbut))
     +             // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
              else ! sans le numero de ligne 
                l=litem(ptbut)+lligtx(j)      ! nombre total de caracteres
                l=min( float(l) , dx/siztxt(ptbut) ) ! nombre de caracteres affichables 
                call txtsrn(item(ptbut)(1:litem(ptbut)) 
     +             // ligtxt(j)(1+shift(ptbut):) ,l,posx,posy)
              endif
              endif
            endif
            goto 1
          endif
          pppast=ptpast
          markag=.false.
          call afftxt(ptbut)
        elseif(car.eq.pad_up)then 
          do i=1,max(1,nbline(ptbut)/2)
            call uptxt(ptbut)
          enddo
          call afftxt(ptbut)
        elseif(car.eq.pad_down)then 
          do i=1,max(1,nbline(ptbut)/2)
            call dowtxt(ptbut)
          enddo
          call afftxt(ptbut)
        elseif(car.eq.pad_left)then 
          shift(ptbut)=max(shift(ptbut)-lligtx(j)/3,0)
          call afftxt(ptbut)
        elseif(car.eq.pad_right)then 
          shift(ptbut)=min(shift(ptbut)+lligtx(j)/3,238)
          call afftxt(ptbut)
        elseif(car.eq.marg_left)then  !  debut du texte 
          shift(ptbut)=0
          call afftxt(ptbut)
        elseif(car.eq.marg_right)then  ! la fin du texte 
          shift(ptbut)=max(lligtx(j)-0.5*dx/siztxt(ptbut),0.)
          call afftxt(ptbut)
        elseif(ichar(car).ge.128)then
          call instxt(ptbut,'Text is read-only')
          call afftxt(ptbut)
          call dring
          markag=.false.
        else
          desig=.true.
        endif
      endif
c      do i=ltxto,1,-1  ! bonne taille de txto 
c        if(txto(i:i).ne.' ')then
c           ltxto=i
c           return
c        endif
c      enddo
      end
