       subroutine chtrgl
c---------------------------------------------------
c     but : chainage des triangles par sous domaine
c---------------------------------------------------
      include 'emc2_commons.ins'
        integer i,j
        do 10 i=1,nbsd
           tetsd(i)=finsd
10      continue
        do 20 i=1,nbt
         j=reft(i)
         reft(i)=tetsd(j)
         tetsd(j)=i
20      continue
        do 30 i=1,nbsd
         if(ptorsd(i).eq.i) then
           strfsd(i) = 1.
         else
           tetsd(i)=ptorsd(i)
         endif
30      continue
        end
