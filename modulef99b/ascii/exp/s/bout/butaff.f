      subroutine butaff(ptbut)
      integer ptbut
c     affiche le bouton pointe par ptbut
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c ======================================================================

      if(ptbut.le.0)return
      if(typbut(ptbut).eq.0)return  ! cas boutons detruits 
      call draw3(0)
      goto(1,2,3,4,5,6,7),typbut(ptbut)
        call wchari(typbut(ptbut),
     +          'BUTAFF TYPE INCONNU')                                  #FR
c    +          'BUTAFF UNKNOWN TYPE')                                  #GB
        call dring
1     continue
c        if(typbut(ptbut).eq.but)then
        call afbut(ptbut)
        return
2     continue
c        if(typbut(ptbut).eq.cadr)then 
        call afcadr(ptbut)
        return
3     continue
c        if(typbut(ptbut).eq.comment)then
        call afcomm(ptbut)
        return
4     continue
c        if(typbut(ptbut).eq.tecran)then
        call afecra(ptbut)
        return
5     continue
c        if(typbut(ptbut).eq.intxt)then 
        call afintx(ptbut)
        return
6     continue
c        if(typbut(ptbut).eq.outxt)then 
        call afoutx(ptbut)
        return
7     continue
c        if(typbut(ptbut).eq.curs)then
        call afcur(ptbut)
        return
      end  
