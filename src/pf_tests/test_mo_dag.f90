program test_mo_dag
  use mo_unittest, only: test_case, test_suite
  use mo_dag, only: dag, branching, order_t
  use mo_kind, only: i8

  implicit none

  type(test_suite) :: suite
  call suite%run('dag_sort', test_dag_sort)
  call suite%run('dag_single_node', test_dag_single_node)
  call suite%run('dag_cycle_detection', test_dag_cycle_detection)
  call suite%run('dag_dependencies', test_dag_dependencies)
  call suite%run('dag_dependents', test_dag_dependents)
  call suite%run('dag_subgraph', test_dag_subgraph)
  call suite%run('dag_tag_to_id', test_dag_tag_to_id)
  call suite%run('branching_basic', test_branching_basic)
  call suite%run('dag_levelsort_with_root', test_dag_levelsort_with_root)
  call suite%run('dag_destroy', test_dag_destroy)
  call suite%finish()

contains

  !> \brief Check topological sorting and level grouping.
  subroutine test_dag_sort(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    integer(i8),dimension(:),allocatable :: order
    type(order_t) :: ord
    integer(i8) :: istat

    !    1 -> 2 -> 6
    !    |    |    A
    !    V    V    |
    !    3 <- 5 -> 4
    !
    ! order: 1 2 5 3 4 6
    call network%init(6_i8)
    call network%set_sources(2_i8,[1_i8])     ! 2 depends on 1
    call network%set_sources(3_i8,[5_i8,1_i8])   ! 3 depends on 5 and 1
    call network%set_sources(4_i8,[5_i8])     ! 4 depends on 5
    call network%set_sources(5_i8,[2_i8])     ! 5 depends on 2
    call network%set_sources(6_i8,[2_i8,4_i8])   ! 6 depends on 2 and 4

    ! toposort
    call network%toposort(order,istat)
    call test%assert_true(allocated(order), "order allocated")
    if (allocated(order)) then
      call test%assert_equal(order, int([1, 2, 5, 3, 4, 6], i8), 'dag: check toposort order')
    end if
    call test%assert_equal(istat, 0_i8, 'dag: check toposort istat')

    ! levelsort
    call network%levelsort(ord, istat)
    call test%assert_true(allocated(ord%id), "ord%id allocated")
    if (allocated(ord%id)) then
      call test%assert_equal(ord%id, int([1, 2, 5, 3, 4, 6], i8), 'dag: check levelsort order')
    end if
    call test%assert_equal(istat, 0_i8, 'dag: check levelsort istat')
    if (istat == 0_i8) call test%assert_equal(ord%n_levels, 5_i8, 'dag: check levelsort number of levels')
    call test%assert_true(allocated(ord%level_size), "ord%level_size allocated")
    if (allocated(ord%level_size)) then
      call test%assert_equal(ord%level_size, int([1, 1, 1, 2, 1], i8), 'dag: check levelsort size')
    end if
  end subroutine test_dag_sort

  !> \brief Sort a graph with one node.
  subroutine test_dag_single_node(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    integer(i8),dimension(:),allocatable :: order
    integer(i8) :: istat

    ! Test single node DAG
    call network%init(1_i8)
    call network%toposort(order,istat)
    call test%assert_equal(istat, 0_i8, 'dag: check toposort istat for single node')
    call test%assert_true(allocated(order), "order allocated")
    if (allocated(order)) then
      call test%assert_equal(order, int([1], i8), 'dag: check toposort order for single node')
    end if
  end subroutine test_dag_single_node

  !> \brief Check that topological sorting detects a cycle.
  subroutine test_dag_cycle_detection(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    integer(i8),dimension(:),allocatable :: order
    integer(i8) :: istat

    ! Test cycle detection
    call network%init(3_i8)
    call network%set_sources(1_i8, [2_i8])     ! 1 -> 2
    call network%set_sources(2_i8, [3_i8])     ! 2 -> 3
    call network%set_sources(3_i8, [1_i8])     ! 3 -> 1  (cycle!)

    call network%toposort(order,istat)
    call test%assert_equal(istat, -1_i8, 'dag: check toposort istat for cycle')
    call test%assert_equal(allocated(order), .false., 'dag: check that order is not allocated for cycle')
  end subroutine test_dag_cycle_detection

  !> \brief Find transitive dependencies for several nodes.
  subroutine test_dag_dependencies(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    integer(i8),dimension(:),allocatable :: deps

    ! Test dependency graph
    call network%init(5_i8)
    call network%set_sources(2_i8, [1_i8])     ! 2 depends on 1
    call network%set_sources(3_i8, [5_i8,1_i8]) ! 3 depends on 5 and 1
    call network%set_sources(4_i8, [5_i8])     ! 4 depends on 5
    call network%set_sources(5_i8, [2_i8])     ! 5 depends on 2

    ! Test dependencies for node 2 (should return 1)
    call network%dependencies(2_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(size(deps, kind=i8), 1_i8, 'dag: check number of dependencies for node 2')
      if (size(deps, kind=i8) == 1_i8) then
        call test%assert_equal(deps(1), 1_i8, 'dag: check dependency for node 2')
      end if
    end if

    ! Test dependencies for node 3 (should return 1 and 5)
    call network%dependencies(3_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(size(deps, kind=i8), 3_i8, 'dag: check number of dependencies for node 3')
      if (size(deps, kind=i8) == 3_i8) then
        call test%assert_equal(deps(1), 1_i8, 'dag: check first dependency for node 3')
        call test%assert_equal(deps(2), 2_i8, 'dag: check second dependency for node 3')
        call test%assert_equal(deps(3), 5_i8, 'dag: check third dependency for node 3')
      end if
    end if

    ! Test dependencies for node 1 (should return 0)
    call network%dependencies(1_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(size(deps, kind=i8), 0_i8, 'dag: check number of dependencies for node 1')
    end if
  end subroutine test_dag_dependencies

  !> \brief Find transitive dependents of several nodes.
  subroutine test_dag_dependents(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    integer(i8),dimension(:),allocatable :: deps

    ! Test dependency graph
    call network%init(5_i8)
    call network%set_sources(2_i8, [1_i8])     ! 2 depends on 1
    call network%set_sources(3_i8, [5_i8,1_i8]) ! 3 depends on 5 and 1
    call network%set_sources(4_i8, [5_i8])     ! 4 depends on 5
    call network%set_sources(5_i8, [2_i8])     ! 5 depends on 2

    ! Test dependents for node 1 (should return 2 and 3)
    call network%dependents(1_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(size(deps, kind=i8), 4_i8, 'dag: check number of dependents for node 1')
      if (size(deps, kind=i8) == 4_i8) then
        call test%assert_equal(deps(1), 2_i8, 'dag: check first dependent for node 1')
        call test%assert_equal(deps(2), 3_i8, 'dag: check second dependent for node 1')
        call test%assert_equal(deps(3), 4_i8, 'dag: check third dependent for node 1')
        call test%assert_equal(deps(4), 5_i8, 'dag: check fourth dependent for node 1')
      end if
    end if

    ! Test dependents for node 5 (should return 3 and 4)
    call network%dependents(5_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(size(deps, kind=i8), 2_i8, 'dag: check number of dependents for node 5')
      if (size(deps, kind=i8) == 2_i8) then
        call test%assert_equal(deps(1), 3_i8, 'dag: check first dependent for node 5')
        call test%assert_equal(deps(2), 4_i8, 'dag: check second dependent for node 5')
      end if
    end if

    ! Test dependents for node 2 (should return 5)
    call network%dependents(2_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(size(deps, kind=i8), 3_i8, 'dag: check number of dependents for node 2')
      if (size(deps, kind=i8) == 3_i8) then
        call test%assert_equal(deps(1), 3_i8, 'dag: check first dependent for node 2')
        call test%assert_equal(deps(2), 4_i8, 'dag: check second dependent for node 2')
        call test%assert_equal(deps(3), 5_i8, 'dag: check third dependent for node 2')
      end if
    end if
  end subroutine test_dag_dependents

  !> \brief Extract and sort the ancestors of a node.
  subroutine test_dag_subgraph(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network, subgraph
    integer(i8),dimension(:),allocatable :: order
    integer(i8) :: istat

    ! Test subgraph generation
    call network%init(6_i8)
    call network%set_sources(2_i8, [1_i8])     ! 2 depends on 1
    call network%set_sources(3_i8, [5_i8,1_i8]) ! 3 depends on 5 and 1
    call network%set_sources(4_i8, [5_i8])     ! 4 depends on 5
    call network%set_sources(5_i8, [2_i8])     ! 5 depends on 2
    call network%set_sources(6_i8, [2_i8,4_i8]) ! 6 depends on 2 and 4

    ! Generate subgraph containing nodes starting at node 3
    subgraph = network%subgraph([3_i8])

    call subgraph%toposort(order, istat)
    call test%assert_equal(istat, 0_i8, 'dag: check subgraph toposort istat')
    call test%assert_true(allocated(order), "order allocated")
    if (allocated(order)) then
      call test%assert_equal(size(order, kind=i8), 4_i8, 'dag: check subgraph order size')
    end if

    ! The subgraph should contain the nodes 1, 3, 5 in topological order
    ! Node 1 should have no dependencies
    ! Node 3 depends on 1 and 5
    ! Node 5 depends on 2 (but 2 is not in the subgraph)
  end subroutine test_dag_subgraph

  !> \brief Translate external tags into graph node indices.
  subroutine test_dag_tag_to_id(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    integer(i8) :: id

    ! Test tag to id mapping with custom tags
    call network%init(4_i8, [10_i8, 20_i8, 30_i8, 40_i8])

    ! Test tag to id mapping
    id = network%tag_to_id(10_i8)
    call test%assert_equal(id, 1_i8, 'dag: check tag_to_id for tag 10')

    id = network%tag_to_id(20_i8)
    call test%assert_equal(id, 2_i8, 'dag: check tag_to_id for tag 20')

    id = network%tag_to_id(30_i8)
    call test%assert_equal(id, 3_i8, 'dag: check tag_to_id for tag 30')

    id = network%tag_to_id(40_i8)
    call test%assert_equal(id, 4_i8, 'dag: check tag_to_id for tag 40')

    ! Test non-existent tag
    id = network%tag_to_id(99_i8)
    call test%assert_equal(id, -1_i8, 'dag: check tag_to_id for non-existent tag')
  end subroutine test_dag_tag_to_id

  !> \brief Check the structure and traversal of a branching network.
  subroutine test_branching_basic(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(branching) :: river
    integer(i8), parameter :: down(5) = [2_i8, 3_i8, 0_i8, 2_i8, 4_i8]
    integer(i8), allocatable :: order(:), deps(:)
    integer(i8) :: istat
    logical, allocatable :: mat(:,:)

    call river%init(down)
    call test%assert_true(allocated(river%sinks), "river%sinks allocated")
    if (allocated(river%sinks)) then
      call test%assert_equal(size(river%sinks, kind=i8), 1_i8, 'branching: check single sink')
      if (size(river%sinks, kind=i8) == 1_i8) then
        call test%assert_equal(river%sinks(1), 3_i8, 'branching: check single sink index')
      end if
    end if

    call river%toposort(order, istat)
    call test%assert_equal(istat, 0_i8, 'branching: toposort istat')
    call test%assert_true(allocated(order), "order allocated")
    if (allocated(order)) then
      call test%assert_equal(order, int([1, 5, 4, 2, 3], i8), 'branching: toposort order')
    end if

    call test%assert_equal(river%n_sources(2_i8), 2_i8, 'branching: n_sources for node 2')
    call test%assert_equal(river%n_targets(2_i8), 1_i8, 'branching: n_targets for node 2')

    call river%dependencies(3_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(deps, int([1, 2, 4, 5], i8), 'branching: all dependencies for node 3')
    end if

    call river%dependents(1_i8, deps)
    call test%assert_true(allocated(deps), "deps allocated")
    if (allocated(deps)) then
      call test%assert_equal(deps, int([2, 3], i8), 'branching: all dependents for node 1')
    end if

    call river%adjacency_matrix(mat)
    call test%assert_true(allocated(mat), "adjacency matrix allocated")
    if (.not. allocated(mat)) return
    call test%assert_equal(shape(mat), [5, 5], "adjacency matrix shape")
    if (any(shape(mat) /= [5, 5])) return
    call test%assert_true(mat(2,1), 'branching: adjacency matrix (2 depends on 1)')
    call test%assert_true(mat(3,2), 'branching: adjacency matrix (3 depends on 2)')
    call test%assert_false(mat(1,2), 'branching: adjacency matrix (1 depends on 2)')

    call river%destroy()
  end subroutine test_branching_basic

  !> \brief Check level sorting with the root option.
  subroutine test_dag_levelsort_with_root(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    type(order_t) :: ord
    integer(i8) :: istat

    ! Test levelsort with root option (reverse)
    call network%init(6_i8)
    call network%set_sources(2_i8, [1_i8])     ! 2 depends on 1
    call network%set_sources(3_i8, [5_i8,1_i8])   ! 3 depends on 5 and 1
    call network%set_sources(4_i8, [5_i8])     ! 4 depends on 5
    call network%set_sources(5_i8, [2_i8])     ! 5 depends on 2
    call network%set_sources(6_i8, [2_i8,4_i8])   ! 6 depends on 2 and 4

    ! level sort with root option
    call network%levelsort(ord, istat, root=.true.)
    call test%assert_equal(istat, 0_i8, 'dag: check levelsort istat with root')
    if (istat == 0_i8) call test%assert_equal(ord%n_levels, 5_i8, 'dag: check levelsort number of levels with root')
  end subroutine test_dag_levelsort_with_root

  !> \brief Check repeated destruction and reuse of graph objects.
  subroutine test_dag_destroy(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(dag) :: network
    type(branching) :: river

    call network%destroy()
    call river%destroy()
    call network%init(2_i8)
    call river%init([2_i8, 0_i8])
    call network%destroy()
    call river%destroy()
    call network%destroy()
    call river%destroy()
    call test%assert_equal(network%n_nodes, 0_i8)
    call test%assert_equal(river%n_nodes, 0_i8)
    call test%assert_false(allocated(network%tags))
    call test%assert_false(allocated(network%nodes))
    call test%assert_false(allocated(river%tags))
    call test%assert_false(allocated(river%down))
    call test%assert_false(allocated(river%up))

    call network%init(1_i8)
    call river%init([0_i8])
    call test%assert_equal(network%tag_to_id(1_i8), 1_i8)
    call test%assert_equal(river%n_nodes, 1_i8)
  end subroutine test_dag_destroy

end program test_mo_dag
