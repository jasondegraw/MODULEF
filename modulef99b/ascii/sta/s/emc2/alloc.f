      integer function alloc()
c
c      alloc  recherche une place de alloc dans bd on la retourne dans a
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
 
         do 9001 alloc=1,mxbd
           if(bd(0,alloc).eq.vide)then
             ptbd=max(ptbd,alloc)
             nbnode(alloc)=2
             raison(alloc)=1.
             nuref (gauche,alloc)=0
             nuref (droit ,alloc)=0
             nuref1(gauche,alloc)=0
             nuref1(droit ,alloc)=0
             nuref2(gauche,alloc)=0
             nuref2(droit ,alloc)=0
             fissur(alloc)=.false.
             adp1(alloc)=nul
             adp2(alloc)=nul
             adjabd(alloc)=nil
             bd(0,alloc)=-99.
             bd(1,alloc)=0.
             bd(2,alloc)=0.
             bd(3,alloc)=0.
             bd(4,alloc)=0.
             bd(5,alloc)=0.

             return
           endif
9001     continue
         print *,' mxbd =',mxbd
         call scrtch('ALLOC:ERREUR:PLUS DE PLACE LIBRE DANS BD')
         alloc=nul
      return
      end
