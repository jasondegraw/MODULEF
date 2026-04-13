      subroutine instxt(ptbut,txto)
      integer ptbut
      character*(*) txto
c     insert txto sur le bouton de type "outxt" pointe par ptbut
c         ( on insert cette ligne en premiere position)
c     en in:
c       ptbut = pointeur sur bouton
c       txto  = chaine a afficher
       include 'boutons.ins'
C ======================================================================
      integer i,nu,ltxto
      
      nu=len(txto)  
      do ltxto=nu,1,-1
         if(txto(ltxto:ltxto).ne.' ')goto 1
      enddo
      ltxto=1
1     continue
      if(ptbut.le.0)then ! si pas de outxt on imprime 
        print*,'> ',txto(1:ltxto)
        return
      endif
c     on met txto en premiere ligne vue
      i=pretxt(ptbut)
      nu=llnum(i)
c        recherche la precedante de la 1iere ligne vue
      if(i-1.lt.pttxt(ptbut))then
        i=pttxt(ptbut)+memtxt(ptbut)-1
      else
        i=i-1
      endif
c     ici  i pointe sur la precedante de la 1ere ligne
      pretxt(ptbut)=i                  ! texte de la ligne 
      ligtxt(pretxt(ptbut))=txto
      lligtx(pretxt(ptbut))=ltxto      ! nombre de caracteres de la ligne 
      llnum(pretxt(ptbut))=nu+1        ! incremente le numero de ligne 
      bastxt(ptbut)=pretxt(ptbut)
      end 
