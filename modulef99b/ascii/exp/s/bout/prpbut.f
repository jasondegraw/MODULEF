      subroutine prpbut(fen,ptbut)
      integer ptbut
      real fen(4)
c     preparation du bouton pointe par ptbut
c     en in:
c       ptbut = pointeur sur bouton
c       fen   = fenetre (en cm.) dans la quelle les coordonnees relatives du bouton
c               seront calculees pour donner des coordonnees en cm.
       include 'boutons.ins'
       include 'external_boutons.ins'
C ======================================================================
      real  ax,bx,ay,by
      
      if(ptbut.le.0)return
      if(typbut(ptbut).eq.0)return  ! cas boutons detruits 
      ax=fen(2)-fen(1)
      bx=fen(1)
      ay=fen(4)-fen(3)
      by=fen(3) 
      if(ax.ne.0..and.ay.ne.0.)then
        xycm(1,ptbut)=ax*xynorm(1,ptbut)+bx      ! touche en cm. 
        xycm(2,ptbut)=ax*xynorm(2,ptbut)+bx      ! touche en cm. 
        xycm(3,ptbut)=ay*xynorm(3,ptbut)+by      ! touche en cm. 
        xycm(4,ptbut)=ay*xynorm(4,ptbut)+by      ! touche en cm. 
      endif
         
      goto(1,2,3,4,5,6,7),typbut(ptbut)
        print*,'PRPBUT TYPE INCONNU:',typbut(ptbut)
        call dring
1     continue
c      if(typbut(ptbut).eq.but)then
        call prbut(ptbut)
        return
2     continue
c      if(typbut(ptbut).eq.cadr)then 
        call prcadr(ptbut)
        return
3     continue
c      if(typbut(ptbut).eq.comment)then
        call prcomm(ptbut)
        return
4     continue
c      if(typbut(ptbut).eq.tecran)then
        call precra(ptbut)
        return
5     continue
c      if(typbut(ptbut).eq.intxt)then 
        call printx(ptbut)
        return
6     continue
c      if(typbut(ptbut).eq.outxt)then 
        call proutx(ptbut)
        return
7     continue
c      if(typbut(ptbut).eq.curs)then
        call prcur(ptbut)
        return
      end

