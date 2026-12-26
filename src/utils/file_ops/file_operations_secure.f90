module file_operations_secure
    use error_handling_core, only: clear_error_context, error_context_t, &
        ERROR_FILE_OPERATION_FAILED, ERROR_MISSING_FILE, &
        ERROR_PERMISSION_DENIED, ERROR_SUCCESS, &
        safe_write_context, safe_write_message, &
        safe_write_suggestion
    use fortstd_status, only: status_t
    use fortstd_system, only: file_copy, folder_create, name_rename
    use path_security, only: validate_path_security
    implicit none
    private

    ! Public procedures
    public :: safe_remove_file
    public :: safe_move_file
    public :: safe_mkdir

contains

    subroutine safe_remove_file(filename, error_ctx)
        character(len=*), intent(in) :: filename
        type(error_context_t), intent(out) :: error_ctx

        character(len=:), allocatable :: safe_filename
        logical :: file_exists
        integer :: unit, iostat, close_iostat

        call clear_error_context(error_ctx)

        ! Validate filename path security first
        call validate_path_security(filename, safe_filename, error_ctx)
        if (error_ctx%error_code /= ERROR_SUCCESS) return

        ! Check if file exists before attempting deletion
        inquire (file=safe_filename, exist=file_exists)
        if (.not. file_exists) then
            ! File doesn't exist - this is not an error, just return success
            return
        end if

        open (newunit=unit, file=safe_filename, status='old', iostat=iostat)
        if (iostat /= 0) then
            ! File might be locked or inaccessible
            error_ctx%error_code = ERROR_FILE_OPERATION_FAILED
            call safe_write_message( &
                error_ctx, &
                "Cannot open file for deletion: "//trim(safe_filename))
            call safe_write_suggestion( &
                error_ctx, &
                "Check file permissions and that file is not in use")
            return
        end if

        close (unit, status='delete', iostat=close_iostat)
        if (close_iostat /= 0) then
            error_ctx%error_code = ERROR_FILE_OPERATION_FAILED
            call safe_write_message( &
                error_ctx, &
                "Failed to delete file: "//trim(safe_filename))
            call safe_write_suggestion( &
                error_ctx, &
                "File may be locked or system may deny deletion")
        end if

    end subroutine safe_remove_file

    subroutine safe_move_file(source_file, target_file, error_ctx)
        character(len=*), intent(in) :: source_file
        character(len=*), intent(in) :: target_file
        type(error_context_t), intent(out) :: error_ctx

        character(len=:), allocatable :: safe_source, safe_target
        logical :: source_exists
        type(status_t) :: status

        call clear_error_context(error_ctx)

        ! Validate both file paths for security
        call validate_move_file_paths(source_file, target_file, safe_source, &
            safe_target, error_ctx)
        if (error_ctx%error_code /= ERROR_SUCCESS) return

        ! Check source file exists
        inquire (file=safe_source, exist=source_exists)
        if (.not. source_exists) then
            error_ctx%error_code = ERROR_MISSING_FILE
            call safe_write_message(error_ctx, &
                "Source file does not exist: "//safe_source)
            return
        end if

        call name_rename(safe_source, safe_target, status)
        if (status%ok()) return
        ! A target on another file system cannot be reached by renaming.
        call file_copy(safe_source, safe_target, status)
        if (.not. status%ok()) then
            error_ctx%error_code = ERROR_FILE_OPERATION_FAILED
            call safe_write_message(error_ctx, &
                "Cannot move "//safe_source//" to "//safe_target)
            return
        end if
        call safe_remove_file(safe_source, error_ctx)

    end subroutine safe_move_file

    ! Validate file paths for move operation
    subroutine validate_move_file_paths(source_file, target_file, safe_source, &
            safe_target, error_ctx)
        character(len=*), intent(in) :: source_file, target_file
        character(len=:), allocatable, intent(out) :: safe_source, safe_target
        type(error_context_t), intent(out) :: error_ctx

        call validate_path_security(source_file, safe_source, error_ctx)
        if (error_ctx%error_code /= ERROR_SUCCESS) return

        call validate_path_security(target_file, safe_target, error_ctx)
    end subroutine validate_move_file_paths

    subroutine safe_mkdir(directory_path, error_ctx)
        character(len=*), intent(in) :: directory_path
        type(error_context_t), intent(out) :: error_ctx

        character(len=:), allocatable :: safe_dir_path
        type(status_t) :: status

        call clear_error_context(error_ctx)

        ! Validate directory path
        call validate_path_security(directory_path, safe_dir_path, error_ctx)
        if (error_ctx%error_code /= ERROR_SUCCESS) return

        call folder_create(safe_dir_path, status, permissions=int(o'755'), &
            parents=.true.)
        if (.not. status%ok()) then
            error_ctx%error_code = ERROR_PERMISSION_DENIED
            error_ctx%recoverable = .false.
            call safe_write_message( &
                error_ctx, &
                "Failed to create directory - permission denied or invalid path")
            call safe_write_suggestion( &
                error_ctx, &
                "Check directory permissions and path validity")
            call safe_write_context(error_ctx, "directory creation")
        end if
    end subroutine safe_mkdir

end module file_operations_secure
