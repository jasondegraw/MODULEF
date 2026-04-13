      integer function getbit(mot,i)
      integer i,mot
c     renvoie le ieme bit de mot
       include 'td2d.ins'
c================================================================
      getbit=iand(mot,mask(i))
      if(getbit.ne.non)getbit=oui
      end

