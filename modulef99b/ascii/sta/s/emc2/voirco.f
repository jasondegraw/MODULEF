      subroutine voirco(ptcomp)
      integer ptcomp
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
 
      integer pt,refbd,nuextr
 
      if(ptcomp.eq.nil)then
        call scrtch('Voir composante vide?...')
        return
      endif
      refbd=caar(ptcomp)
      nuextr=cdar(ptcomp)
1     continue
      call draw3(0)
      call thick(epais)
      call draw(bd(0,refbd))
      pt=conx(nuextr,refbd)
      nuextr=cnx(nuextr,refbd)
      refbd=pt
      if(refbd.ne.caar(ptcomp).or.nuextr.ne.cdar(ptcomp))then
        goto 1
      endif
      call thick(mince)
      return
      end
