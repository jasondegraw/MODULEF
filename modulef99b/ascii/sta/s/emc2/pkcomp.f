      integer function pkcomp(refbd)
      integer refbd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     pkcomp=pointeur sur un cons dont le car et le cdr pointent
c        sur des deux composantes aux  quelles l'element refbd appartien
c        le car pointe sur celui qui est le plus probable d'apres la
c        position de designation
 
      integer  sens
      external sens
c
      if(sens(refbd).eq.gauche)then
        pkcomp=cons(compos(gauche,refbd),compos(droit,refbd))
      else
        pkcomp=cons(compos(droit,refbd),compos(gauche,refbd))
      endif
c      print*,'pkcomp: l''element',refbd,' appartient aux 2 composantes'
c     +     ,car(pkcomp),' et',cdr(pkcomp)
      return
      end
