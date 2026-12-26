module file_search_secure
    use error_handling_core, only: clear_error_context, error_context_t, &
        ERROR_SUCCESS
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_exists, folder_exists, folder_list, &
        KIND_FOLDER, KIND_LINK
    use path_security, only: validate_path_security
    use string_utils, only: matches_pattern
    implicit none
    private

    ! Public procedures
    public :: safe_find_files
    public :: safe_find_files_with_glob ! Enhanced API for directory+pattern
    public :: safe_find_files_recursive ! Enhanced API for recursive search

contains

    subroutine safe_find_files(pattern, files, error_ctx)
        !! The names that match `pattern`, in which '*' stands for any text
        !! without '/', and '**/' for any folders. Hidden names match only a
        !! pattern that starts with '.'.
        character(len=*), intent(in) :: pattern
        character(len=:), allocatable, intent(out) :: files(:)
        type(error_context_t), intent(out) :: error_ctx

        character(len=:), allocatable :: safe_pattern
        type(string_list_t) :: found
        integer :: i, longest

        call clear_error_context(error_ctx)

        call validate_path_security(pattern, safe_pattern, error_ctx)
        if (error_ctx%error_code /= ERROR_SUCCESS) then
            ! Leave files unallocated on validation error
            return
        end if

        safe_pattern = trim(safe_pattern)
        if (index(safe_pattern, '**/') == 1) safe_pattern = './'//safe_pattern
        call expand('', safe_pattern, found)

        longest = 256
        do i = 1, found%n
            longest = max(longest, len(found%items(i)%s))
        end do
        allocate (character(len=longest) :: files(found%n))
        do i = 1, found%n
            files(i) = found%items(i)%s
        end do
    end subroutine safe_find_files

    ! Enhanced API: Find files with directory and glob pattern
    subroutine safe_find_files_with_glob(directory, pattern, files, error_ctx)
        character(len=*), intent(in) :: directory, pattern
        character(len=:), allocatable, intent(out) :: files(:)
        type(error_context_t), intent(out) :: error_ctx

        if (trim(directory) == "." .or. len_trim(directory) == 0) then
            call safe_find_files(trim(pattern), files, error_ctx)
        else
            call safe_find_files(trim(directory)//"/"//trim(pattern), files, &
                error_ctx)
        end if
    end subroutine safe_find_files_with_glob

    ! Enhanced API: Recursive file finding
    subroutine safe_find_files_recursive(base_dir, pattern, files, error_ctx)
        character(len=*), intent(in) :: base_dir, pattern
        character(len=:), allocatable, intent(out) :: files(:)
        type(error_context_t), intent(out) :: error_ctx

        call safe_find_files_with_glob(base_dir, "**/"//trim(pattern), files, &
            error_ctx)
    end subroutine safe_find_files_recursive

    recursive subroutine expand(folder, pattern, found)
        !! Appends the matches of `pattern` in `folder`, which is empty or
        !! ends with '/'.
        character(len=*), intent(in) :: folder, pattern
        type(string_list_t), intent(inout) :: found

        character(len=:), allocatable :: part, rest
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        integer :: slash, i

        slash = index(pattern, '/')
        if (slash == 0) then
            part = pattern
            rest = ''
        else
            part = pattern(:slash - 1)
            rest = pattern(slash + 1:)
        end if

        if (part == '**' .and. slash > 0) then
            call expand(folder, rest, found)
        else if (index(part, '*') == 0) then
            if (slash > 0) then
                call expand(folder//part//'/', rest, found)
            else if (file_exists(folder//part)) then
                call found%push(folder//part)
            end if
            return
        end if

        if (len(folder) == 0) then
            call folder_list('.', names, kinds, status)
        else
            call folder_list(folder, names, kinds, status)
        end if
        if (.not. status%ok()) return
        call sort_names(names, kinds)
        do i = 1, names%n
            associate (name => names%items(i)%s)
                if (name(1:1) == '.' .and. part(1:1) /= '.') cycle
                if (part == '**' .and. slash > 0) then
                    if (is_folder(folder//name, kinds(i))) &
                        call expand(folder//name//'/', pattern, found)
                else if (matches_pattern(name, part)) then
                    if (slash == 0) then
                        call found%push(folder//name)
                    else if (is_folder(folder//name, kinds(i))) then
                        call expand(folder//name//'/', rest, found)
                    end if
                end if
            end associate
        end do
    end subroutine expand

    logical function is_folder(name, kind)
        character(len=*), intent(in) :: name
        integer, intent(in) :: kind

        is_folder = kind == KIND_FOLDER
        if (kind == KIND_LINK) is_folder = folder_exists(name)
    end function is_folder

    subroutine sort_names(names, kinds)
        type(string_list_t), intent(inout) :: names
        integer, intent(inout) :: kinds(:)

        character(len=:), allocatable :: name
        integer :: i, j, kind

        do i = 2, names%n
            call move_alloc(names%items(i)%s, name)
            kind = kinds(i)
            j = i - 1
            do while (j > 0)
                if (names%items(j)%s <= name) exit
                call move_alloc(names%items(j)%s, names%items(j + 1)%s)
                kinds(j + 1) = kinds(j)
                j = j - 1
            end do
            call move_alloc(name, names%items(j + 1)%s)
            kinds(j + 1) = kind
        end do
    end subroutine sort_names

end module file_search_secure
