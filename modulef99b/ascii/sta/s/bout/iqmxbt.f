      subroutine iqmxbt(nbt,nbtmx)
      integer nbt,nbtmx
c     en out:
c        nbt = nombre de boutons
c       nbtmx = nombre de boutons maxi admisible
       include 'boutons.ins'
C ======================================================================
      nbt=nbbut
      nbtmx=maxite
      end
