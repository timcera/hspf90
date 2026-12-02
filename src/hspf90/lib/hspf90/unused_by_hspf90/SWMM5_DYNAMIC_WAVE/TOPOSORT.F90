MODULE modtoposort
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: UNDIRECTED = 1, DIRECTED = 2
   !
   ! Local variable declarations
   !
   INTEGER, ALLOCATABLE, DIMENSION(:) :: adjlist, indegree, looplinks, stack, startpos
   LOGICAL :: examined
   INTEGER :: first, intree, last, looplinkslast
   !
   ! End of declarations
   !
   !!-----------------------------------------------------------------------------
   !!   toposort.c
   !!
   !!   Project:  EPA SWMM5
   !!   Version:  5.0
   !!   Date:     6/19/07   (Build 5.0.010)
   !!             12/5/08   (Build 5.0.014)
   !!             07/30/10  (Build 5.0.019)
   !!   Author:   L. Rossman
   !!
   !!   Topological sorting of conveyance network links
   !!-----------------------------------------------------------------------------
   !#define _CRT_SECURE_NO_DEPRECATE
   !
   !#include <stdlib.h>
   !#include "headers.h"
   !
   !-----------------------------------------------------------------------------
   !  Constants
   !-----------------------------------------------------------------------------
   !enum AdjListType {
   !}    ! type of nodal adjacency list

   !!-----------------------------------------------------------------------------
   !!  Shared variables
   !!-----------------------------------------------------------------------------
   ! number of incoming links to each node
   ! start of a node's outlinks in AdjList
   ! list of outlink indexes for each node

   ! array of nodes "reached" during sorting
   ! position of first node in stack

   ! position of last node added to stack
   ! TRUE if node included in spanning tree
   ! 0 = unexamined,
   ! 1 = in spanning tree,
   ! 2 = chord of spanning tree
   ! state of each link in spanning tree:
   ! list of links which forms a loop

   !!-----------------------------------------------------------------------------
   !!  External functions (declared in funcs.h)
   !!-----------------------------------------------------------------------------
   !!  toposort_sortLinks (called by routing_open)
   !
   !!-----------------------------------------------------------------------------
   !!  Local functions
   !!-----------------------------------------------------------------------------
   !static void createAdjList(int listType)
   !static void adjustAdjList(void)
   !static int  topoSort(int sortedLinks())
   !static void findCycles(void)
   !static void findSpanningTree(int startNode)
   !static void evalLoop(int startLink)
   !static int  traceLoop(int i1, int i2, int k)
   !static void checkDummyLinks(void)                                             !(5.0.014 - LR)
   !

CONTAINS ! number of links in a loop
   !=============================================================================

   SUBROUTINE toposort_sortlinks(Sortedlinks)
      !
      !  Input:   none
      !  Output:  sortedLinks = array of link indexes in sorted order
      !  Purpose: sorts links from upstream to downstream.
      !
      USE headers
      USE report
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(INOUT), DIMENSION(:) :: Sortedlinks
      !
      ! Local variable declarations
      !
      INTEGER :: i, lstat1, lstat2, lstat3, lstat4, n
      !
      ! End of declarations
      !
      i = 0
      n = 0

      ! --- no need to sort links for Dyn. Wave routing
      DO i = 1, NObjects(LINK)
         Sortedlinks(i) = i
      END DO
      IF (ROutemodel == DW) THEN

         ! --- check for nodes with both incoming and outgoing                 !(5.0.014 - LR)
         !     dummy links (creates ambiguous ordering)                        !(5.0.014 - LR)
         CALL checkdummylinks() !(5.0.014 - LR)
         IF (ERrorcode/=0) RETURN !(5.0.014 - LR)

         ! --- find number of outflow links for each node
         DO i = 1, NObjects(E_NODE)
            NOde(i)%degree = 0
         END DO
         DO i = 1, NObjects(LINK)
            ! --- if upstream node is an outfall, then increment outflow
            !     count for downstream node, otherwise increment count
            !     for upstream node
            n = ARrlink(i)%node1
            IF (ARrlink(i)%direction < 0) n = ARrlink(i)%node2 !(5.0.014 - LR)
            IF (NOde(n)%datatype == E_OUTFALL) THEN
               IF (ARrlink(i)%direction < 0) THEN
                  n = ARrlink(i)%node1 !(5.0.014 - LR)
               ELSE
                  n = ARrlink(i)%node2 !(5.0.014 - LR)
               END IF
               NOde(n)%degree = INT(NOde(n)%degree + 1, KIND=KIND(NOde(n)%degree))
            ELSE
               NOde(n)%degree = INT(NOde(n)%degree + 1, KIND=KIND(NOde(n)%degree))
            END IF
         END DO
         RETURN
      END IF

      ! --- allocate arrays used for topo sorting
      IF (ERrorcode/=0) RETURN
      ALLOCATE(INdegree(NObjects(E_NODE)), stat=lstat1)
      ALLOCATE(STartpos(NObjects(E_NODE)), stat=lstat2)
      ALLOCATE(ADjlist(NObjects(LINK)), stat=lstat3)
      ALLOCATE(STack(NObjects(E_NODE)), stat=lstat4)
      !    if ( InDegree == NULL || StartPos == NULL ||
      !         AdjList == NULL || Stack == NULL )
      !    {
      IF (lstat1/=0 .OR. lstat2/=0 .OR. lstat3/=0 .OR. lstat4/=0) THEN
         CALL report_writeerrormsg(ERR_MEMORY, "")
      ELSE
         ! --- create a directed adjacency list of links leaving each node
         !call createAdjList(DIRECTED)

         ! --- adjust adjacency list for DIVIDER nodes
         !call adjustAdjList()

         ! --- find number of links entering each node
         DO i = 1, NObjects(E_NODE)
            INdegree(i) = 0
         END DO
         DO i = 1, NObjects(LINK)
            INdegree(ARrlink(i)%node2) = INdegree(ARrlink(i)%node2) + 1
         END DO

         ! --- topo sort the links
         n = toposort(Sortedlinks)
      END IF

      ! --- free allocated memory
      DEALLOCATE(INdegree)
      DEALLOCATE(STartpos)
      DEALLOCATE(ADjlist)
      DEALLOCATE(STack)

      ! --- check that all links are included in SortedLinks
      !call findCycles()
      IF (ERrorcode/=0 .AND. n/=NObjects(LINK)) CALL report_writeerrormsg(ERR_LOOP, "")
   END SUBROUTINE toposort_sortlinks


   !
   !!=============================================================================
   !
   !void createAdjList(int listType)
   !!
   !!  Input:   lsitType = DIRECTED or UNDIRECTED
   !!  Output:  none
   !!  Purpose: creates listing of links incident on each node.
   !!
   !{
   !    int i, j, k
   !
   !    ! --- determine degree of each node
   !    !     (for DIRECTED list only count link at its upstream node
   !    !      for UNDIRECTED list count link at both end nodes)
   !    for (i = 0 i < Nobjects(NODE) i++) Node(i).degree = 0
   !    for (j = 0 j < Nobjects(LINK) j++)
   !    {
   !        Node( arrLink(j).node1 ).degree++
   !        if ( listType == UNDIRECTED ) Node( arrLink(j).node2 ).degree++
   !    }
   !
   !    ! --- determine start position of each node in the adjacency list
   !    !     (the adjacency list, AdjList, is one long vector containing
   !    !      the individual node lists one after the other)
   !    StartPos(0) = 0
   !    for (i = 0 i < Nobjects(NODE)-1 i++)
   !    {
   !        StartPos(i+1) = StartPos(i) + Node(i).degree
   !        Node(i).degree = 0
   !    }
   !    Node(Nobjects(NODE)-1).degree = 0
   !
   !    ! --- traverse the list of links once more,
   !    !     adding each link's index to the proper
   !    !     position in the adjacency list
   !    for (j = 0 j < Nobjects(LINK) j++)
   !    {
   !        i = arrLink(j).node1
   !        k = StartPos(i) + Node(i).degree
   !        AdjList(k) = j
   !        Node(i).degree++
   !        if ( listType == UNDIRECTED )
   !        {
   !            i = arrLink(j).node2
   !            k = StartPos(i) + Node(i).degree
   !            AdjList(k) = j
   !            Node(i).degree++
   !        }
   !    }
   !}
   !
   !!=============================================================================
   !
   !void adjustAdjList()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: adjusts adjacency list for Divider nodes so that non-
   !!           diversion link appears before diversion link.
   !!
   !{
   !    int i, j, k, m
   !
   !    ! --- check each node
   !    for (i=0 i<Nobjects(NODE) i++)
   !    {
   !        ! --- skip nodes that are not Dividers
   !        if ( Node(i)%datatype != DIVIDER ) continue
   !        if ( Node(i).degree != 2 ) continue
   !
   !        ! --- switch position of outgoing links at the node if the
   !        !     diversion link appears first in the adjacency list
   !        k = Node(i).subIndex
   !        m = StartPos(i)
   !        j = AdjList(m)
   !        if ( j == Divider(k).link )
   !        {
   !            AdjList(m) = AdjList(m+1)
   !            AdjList(m+1) = j
   !        }
   !    }
   !}
   !
   !=============================================================================

   FUNCTION toposort(Sortedlinks)
      !
      !  Input:   none
      !  Output:  sortedLinks = array of sorted link indexes,
      !           returns number of links successfully sorted
      !  Purpose: performs a stack-based topo sort of the drainage network's links.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: toposort
      INTEGER, INTENT(INOUT), DIMENSION(:) :: Sortedlinks
      !
      ! Local variable declarations
      !
      INTEGER :: i, i1, i2, j, k, mk1, mk2, n
      !
      ! End of declarations
      !

      ! --- initialize a stack which contains nodes with zero in-degree
      FIrst = 0
      LAst = -1
      DO i = 1, NObjects(E_NODE)
         IF (INdegree(i) == 0) THEN
            LAst = LAst + 1
            STack(LAst) = i
         END IF
      END DO

      ! --- traverse the stack, adding each node's outgoing link indexes
      !     to the SortedLinks array in the order processed
      n = 0
      DO WHILE (FIrst <= LAst)
         ! --- determine range of adjacency list indexes belonging to
         !     first node remaining on the stack
         i1 = STack(FIrst)
         mk1 = STartpos(i1)
         mk2 = mk1 + NOde(i1)%degree

         ! --- for each outgoing link from first node on stack
         DO k = mk1, mk2
            ! --- add link index to current position in SortedLinks
            j = ADjlist(k)
            Sortedlinks(n) = j
            n = n + 1

            ! --- reduce in-degree of link's downstream node
            i2 = ARrlink(j)%node2
            INdegree(i2) = INdegree(i2) - 1

            ! --- add downstream node to stack if its in-degree is zero
            IF (INdegree(i2) == 0) THEN
               LAst = LAst + 1
               STack(LAst) = i2
            END IF
         END DO
         FIrst = FIrst + 1
      END DO
      toposort = n
   END FUNCTION toposort


   !
   !!=============================================================================
   !
   !void  findCycles()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: finds all cycles in the drainage network (i.e., closed loops that
   !!           start and end at the same node).
   !!
   !{
   !    int i
   !
   !    ! --- allocate arrays
   !    AdjList  = (int *) calloc(2*Nobjects(LINK), sizeof(int))
   !    StartPos = (int *) calloc(Nobjects(NODE), sizeof(int))
   !    Stack    = (int *) calloc(Nobjects(NODE), sizeof(int))
   !    Examined = (char *) calloc(Nobjects(NODE), sizeof(char))
   !    InTree   = (char *) calloc(Nobjects(LINK), sizeof(char))
   !    LoopLinks = (int *) calloc(Nobjects(LINK), sizeof(int))
   !    if ( StartPos && AdjList && Stack && Examined && InTree && LoopLinks )
   !    {
   !        ! --- create an undirected adjacency list for the nodes
   !        createAdjList(UNDIRECTED)
   !
   !        ! --- set to empty the list of nodes examined and the list
   !        !     of links in the spanning tree
   !        for ( i=0 i<Nobjects(NODE) i++) Examined(i) = 0
   !        for ( i=0 i<Nobjects(LINK) i++) InTree(i) = 0
   !
   !        ! --- find a spanning tree for each unexamined node
   !        !     (cycles are identified as tree is constructed)
   !        for ( i=0 i<Nobjects(NODE) i++)
   !        {
   !            if ( Examined(i) ) continue
   !            Last = -1
   !            findSpanningTree(i)
   !        }
   !    }
   !    FREE(StartPos)
   !    FREE(AdjList)
   !    FREE(Stack)
   !    FREE(Examined)
   !    FREE(InTree)
   !    FREE(LoopLinks)
   !}
   !
   !!=============================================================================
   !
   !void  findSpanningTree(int startNode)
   !!
   !!  Input:   i = index of starting node of tree
   !!  Output:  none
   !!  Purpose: finds continuation of network's spanning tree of links.
   !!
   !{
   !    int nextNode, j, k, m
   !
   !    ! --- examine each link connected to node i
   !    for ( m = StartPos(startNode)
   !          m < StartPos(startNode)+Node(startNode).degree m++ )
   !    {
   !        ! --- find which node (j) connects link k from start node
   !        k = AdjList(m)
   !        if ( arrLink(k).node1 == startNode ) j = arrLink(k).node2
   !        else j = arrLink(k).node1
   !
   !        ! --- if link k is not in the tree
   !        if ( InTree(k) == 0 )
   !        {
   !            ! --- if connecting node already examined,
   !            !     then link k forms a loop mark it as a chord
   !            !     and check if loop forms a cycle
   !            if ( Examined(j) )
   !            {
   !                InTree(k) = 2
   !                evalLoop(k)
   !            }
   !
   !            ! --- otherwise mark connected node as being examined,
   !            !     add it to the node stack, and mark the connecting
   !            !     link as being in the spanning tree
   !            else
   !            {
   !                Examined(j) = 1
   !                Last++
   !                Stack(Last) = j
   !                InTree(k) = 1
   !            }
   !        }
   !    }
   !
   !    ! --- continue to grow the spanning tree from
   !    !     the last node added to the stack
   !    if ( Last >= 0 )
   !    {
   !        nextNode = Stack(Last)
   !        Last--
   !        findSpanningTree(nextNode)
   !    }
   !}
   !
   !!=============================================================================
   !
   !void evalLoop(int startLink)
   !!
   !!  Input:   startLink = index of starting link of a loop
   !!  Output:  none
   !!  Purpose: checks if loop starting with a given link forms a closed cycle.
   !!
   !{
   !    int i                             ! loop list index
   !    int i1, i2                        ! start & end node indexes
   !    int j                             ! index of link in loop
   !    int kount                         ! items per line counter
   !    int isCycle                       ! TRUE if loop forms a cycle
   !
   !    ! --- make startLink the first link in the loop
   !    LoopLinksLast = 0
   !    LoopLinks(0) = startLink
   !
   !    ! --- trace a path on the spanning tree that starts at the
   !    !     tail node of startLink and ends at its head node
   !    i1 = arrLink(startLink).node1
   !    i2 = arrLink(startLink).node2
   !    if ( !traceLoop(i1, i2, startLink) ) return
   !
   !    ! --- check if all links on the path are oriented head-to-tail
   !    isCycle = TRUE
   !    j = LoopLinks(0)
   !    i2 = arrLink(j).node2
   !    for (i=1 i<=LoopLinksLast i++)
   !    {
   !        j = LoopLinks(i)
   !        i1 = arrLink(j).node1
   !        if ( i1 == i2 ) i2 = arrLink(j).node2
   !        else
   !        {
   !            isCycle = FALSE
   !            break
   !        }
   !    }
   !
   !    ! --- print cycle to report file
   !    if ( isCycle )
   !    {
   !        kount = 0
   !        for (i = 0 i <= LoopLinksLast i++)
   !        {
   !            if ( kount % 5 == 0 ) fprintf(Frpt.file, "\n")
   !            kount++
   !            fprintf(Frpt.file, "  %s", arrLink(LoopLinks(i)).ID)
   !            if ( i < LoopLinksLast ) fprintf(Frpt.file, "  -->")
   !        }
   !    }
   !}
   !
   !!=============================================================================
   !
   !int traceLoop(int i1, int i2, int k1)
   !!
   !!  Input:   i1 = index of current node reached while tracing a loop
   !!           i2 = index of final node on the loop
   !!           k1 = index of link which extends loop to node i1
   !!  Output:  returns TRUE if loop can be extended through node i1
   !!  Purpose: tries to extend closed loop through current node.
   !!
   !{
   !    int j, k, m
   !
   !    ! --- if current node equals final node then return with loop found
   !    if ( i1 == i2 ) return TRUE
   !
   !    ! --- examine each link connected to current node
   !    for (m = StartPos(i1) m < StartPos(i1) + Node(i1).degree m++)
   !    {
   !        ! --- ignore link if it comes from predecessor node or if
   !        !     it is not on the spanning tree
   !        k = AdjList(m)
   !        if ( k == k1 || InTree(k) != 1 ) continue
   !
   !        ! --- identify other node that link is connected to
   !        if ( arrLink(k).node1 == i1 ) j = arrLink(k).node2
   !        else                       j = arrLink(k).node1
   !
   !        ! --- try to continue tracing the loop from this node
   !        !     if successful, then add link to loop and return
   !        if ( traceLoop(j, i2, k) )
   !        {
   !            LoopLinksLast++
   !            LoopLinks(LoopLinksLast) = k
   !            return TRUE
   !        }
   !    }
   !
   !    ! --- return false if loop cannot be continued from current node
   !    return FALSE
   !}
   !
   !=============================================================================

   !!  ----  This is a new function added for Release 5.0.014  ----  !!       !(5.0.014 - LR)

   SUBROUTINE checkdummylinks()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: checks for nodes that have both incoming and outgoing dummy links.
      !
      USE headers
      USE report
      !
      ! Local variable declarations
      !
      INTEGER :: i, j, lstat
      INTEGER, ALLOCATABLE, DIMENSION(:) :: marked
      !
      ! End of declarations
      !

      ! --- create an array that marks nodes
      !     (calloc initializes the array to 0)
      ALLOCATE(marked(NObjects(E_NODE)), stat=lstat)
      IF (lstat/=0) THEN
         CALL report_writeerrormsg(ERR_MEMORY, "")
         RETURN
      END IF

      ! --- mark nodes that whose incoming links are all
      !     either dummy links or ideal pumps
      DO i = 1, NObjects(LINK)
         j = ARrlink(i)%node2
         IF (ARrlink(i)%direction < 0) j = ARrlink(i)%node1
         IF ((ARrlink(i)%datatype == E_CONDUIT .AND. ARrlink(i)%xsect%datatype == DUMMY) .OR. &
               & (ARrlink(i)%datatype == E_PUMP .AND. PUmp(ARrlink(i)%subindex)%datatype == &
               IDEAL_PUMP)) &
               & THEN ! !(5.0.019 - LR)
            IF (marked(j) == 0) marked(j) = 1
         ELSE
            marked(j) = -1
         END IF
      END DO

      ! --- find marked nodes with outgoing dummy links or ideal pumps
      DO i = 1, NObjects(LINK)
         IF ((ARrlink(i)%datatype == E_CONDUIT .AND. ARrlink(i)%xsect%datatype == DUMMY) .OR. &
               & (ARrlink(i)%datatype == E_PUMP .AND. PUmp(ARrlink(i)%subindex)%datatype == &
               IDEAL_PUMP)) &
               & THEN ! !(5.0.019 - LR)
            j = ARrlink(i)%node1
            IF (marked(j) > 0) CALL report_writeerrormsg(ERR_MULTI_DUMMY_LINK, NOde(j)%id)
         END IF
      END DO
      DEALLOCATE(marked)
   END SUBROUTINE checkdummylinks
   !
   !!=============================================================================
   !
END MODULE modtoposort
