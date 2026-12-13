fake_eplus_install <- function(parent, ver = LATEST_EPLUS_VER, name = NULL) {
    ver <- standardize_ver(ver)
    if (is.null(name)) name <- paste0("EnergyPlus-", gsub(".", "-", ver, fixed = TRUE))

    dir <- file.path(parent, name)
    dir.create(dir, recursive = TRUE)
    writeLines(paste0("!IDD_Version ", ver), file.path(dir, "Energy+.idd"))
    file.create(file.path(dir, paste0("energyplus", if (is_windows()) ".exe" else "")))
    dir
}

with_clean_eplus_cache <- function(code) {
    old_eplus <- .globals$eplus
    old_scanned <- .globals$eplus_scanned
    old_dirs <- getOption("eplusr.eplus_dirs")
    on.exit({
        .globals$eplus <- old_eplus
        .globals$eplus_scanned <- old_scanned
        options(eplusr.eplus_dirs = old_dirs)
    }, add = TRUE)

    .globals$eplus <- list()
    .globals$eplus_scanned <- FALSE
    options(eplusr.eplus_dirs = NULL)

    force(code)
}

test_that(".onLoad() does not locate EnergyPlus", {
    with_clean_eplus_cache({
        get(".onLoad", envir = asNamespace("eplusr"))("", "eplusr")

        expect_identical(.globals$eplus, list())
        expect_false(.globals$eplus_scanned)
    })
})

test_that("EnergyPlus can be lazily located from eplusr.eplus_dirs", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root)
        options(eplusr.eplus_dirs = root)

        cfg <- eplus_config(LATEST_EPLUS_VER)

        expect_identical(cfg$dir, normalizePath(fake))
        expect_false(.globals$eplus_scanned)
    })
})

test_that("avail_eplus() performs full lazy discovery once", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake_eplus_install(root)
        options(eplusr.eplus_dirs = root)

        expect_true(numeric_version(LATEST_EPLUS_VER) %in% avail_eplus())
        expect_true(.globals$eplus_scanned)
    })
})

test_that("locate_eplus() accepts extra parent and exact installation dirs", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root)

        expect_true(numeric_version(LATEST_EPLUS_VER) %in% locate_eplus(dirs = root))

        .globals$eplus <- list()
        .globals$eplus_scanned <- FALSE

        expect_true(numeric_version(LATEST_EPLUS_VER) %in% locate_eplus(dirs = fake))
    })
})

test_that("locate_eplus() preserves existing custom EnergyPlus paths", {
    with_clean_eplus_cache({
        custom <- fake_eplus_install(tempfile(), name = "custom-eplus")
        root <- tempfile()
        fake_eplus_install(root)

        suppressMessages(use_eplus(custom))
        locate_eplus(dirs = root)

        expect_identical(eplus_config(LATEST_EPLUS_VER)$dir, normalizePath(custom))
    })
})

test_that("invalid extra EnergyPlus dirs are ignored quietly", {
    with_clean_eplus_cache({
        expect_silent(locate_eplus(dirs = file.path(tempdir(), "missing-eplus-dir")))
    })
})

test_that("locate_eplus() and use_eplus() honor candidate priority and highest-version tie-breaking", {
    with_clean_eplus_cache({
        root_explicit <- tempfile("eplus-explicit-")
        root_opt1 <- tempfile("eplus-opt1-")
        root_opt2 <- tempfile("eplus-opt2-")
        on.exit(unlink(c(root_explicit, root_opt1, root_opt2), recursive = TRUE), add = TRUE)

        explicit_901 <- fake_eplus_install(root_explicit, ver = "9.0.1")
        opt1_901 <- fake_eplus_install(root_opt1, ver = "9.0.1")
        opt2_900 <- fake_eplus_install(root_opt2, ver = "9.0.0")

        # Highest version wins regardless of order, and ties pick the first candidate
        options(eplusr.eplus_dirs = c(root_opt2, root_opt1, explicit_901))
        cfg_auto <- suppressMessages(use_eplus("9.0"))
        expect_identical(cfg_auto$dir, normalizePath(opt1_901))

        # Explicit dirs in locate_eplus() overrides previously auto-discovered entry
        locate_eplus(dirs = root_explicit)
        expect_identical(eplus_config("9.0.1")$dir, normalizePath(explicit_901))

        # Updated options(eplusr.eplus_dirs) also refreshes auto-discovered entries
        options(eplusr.eplus_dirs = root_opt1)
        locate_eplus()
        expect_identical(eplus_config("9.0.1")$dir, normalizePath(opt1_901))
    })
})

test_that("install_eplus() appends versioned subdir for macOS portable custom dir", {
    with_clean_eplus_cache({
        parent <- tempfile("eplus-macos-portable-")
        tarball <- tempfile(fileext = ".tar.gz")
        file.create(tarball)
        on.exit(unlink(c(parent, tarball), recursive = TRUE), add = TRUE)

        local_mocked_bindings(
            os_type = function() "macos",
            download_eplus = function(ver, dir, portable = FALSE) {
                res <- 0L
                attr(res, "file") <- tarball
                res
            },
            install_eplus_portable = function(ver, file, dir) {
                res <- 0L
                attr(res, "path") <- dir
                res
            },
            use_eplus = function(eplus) invisible(list(dir = eplus))
        )

        res <- install_eplus("26.2", dir = parent, portable = TRUE, force = TRUE)
        expected <- normalizePath(file.path(parent, "EnergyPlus-26-2-0"), mustWork = FALSE)
        expect_identical(attr(res, "path"), expected)
    })
})

test_that("macOS Qt installer executable is found inside a mounted app bundle", {
    skip_on_os("windows")

    no_ext <- "EnergyPlus-9.4.0-998c4b761e-Darwin-macOS10.15-x86_64"
    mount_dir <- tempfile()
    exec_dir <- file.path(mount_dir, paste0(no_ext, ".app"), "Contents", "MacOS")
    dir.create(exec_dir, recursive = TRUE)

    exec <- file.path(exec_dir, no_ext)
    file.create(exec)
    Sys.chmod(exec, "755")

    expect_identical(macos_qt_installer_exec(mount_dir, no_ext), normalizePath(exec))
})

test_that("macOS Qt installer executable can be found at mounted volume root", {
    skip_on_os("windows")

    no_ext <- "EnergyPlus-9.4.0-998c4b761e-Darwin-macOS10.15-x86_64"
    mount_dir <- tempfile()
    dir.create(mount_dir)

    exec <- file.path(mount_dir, no_ext)
    file.create(exec)
    Sys.chmod(exec, "755")

    expect_identical(macos_qt_installer_exec(mount_dir, no_ext), normalizePath(exec))
})

test_that("macOS Qt installer uses executable from mounted DMG", {
    skip_on_os("windows")

    no_ext <- "EnergyPlus-9.4.0-998c4b761e-Darwin-macOS10.15-x86_64"
    inst <- file.path(tempdir(), paste0(no_ext, ".dmg"))
    mount_dir <- tempfile()
    qt_exec <- file.path(mount_dir, paste0(no_ext, ".app"), "Contents", "MacOS", no_ext)
    used_exec <- NULL
    unmounted <- FALSE

    local_mocked_bindings(
        macos_mount_dmg = function(exec, no_ext) {
            res <- 0L
            attr(res, "mount_dir") <- mount_dir
            res
        },
        macos_unmount_dmg = function(mount_dir) {
            unmounted <<- TRUE
            0L
        },
        macos_qt_installer_exec = function(mount_dir, no_ext) qt_exec,
        install_eplus_qt = function(ver, exec, dir, local = FALSE) {
            used_exec <<- exec
            0L
        }
    )

    res <- install_eplus_macos("9.4", inst, local = TRUE)

    expect_identical(used_exec, qt_exec)
    expect_true(unmounted)
    expect_identical(attr(res, "path"),
        normalizePath("~/Applications/EnergyPlus-9-4-0", mustWork = FALSE)
    )
})

test_that("uninstall_eplus() delegates to platform uninstallers", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root, ver = "23.1")
        dir.create(file.path(fake, "maintenancetool.app", "Contents", "MacOS"), recursive = TRUE)
        file.create(file.path(fake, "maintenancetool.app", "Contents", "MacOS", "maintenancetool"))
        suppressMessages(use_eplus(fake))

        called <- NULL
        local_mocked_bindings(
            os_type = function() "macos",
            uninstall_eplus_macos = function(ver, dir) {
                called <<- "macos"
                0L
            },
            uninstall_eplus_portable = function(ver, dir) {
                called <<- "portable"
                0L
            }
        )

        expect_equal(ignore_attr = TRUE, uninstall_eplus("23.1"), 0L)
        expect_identical(called, "macos")
    })
})

test_that("macOS Qt installations use the maintenance tool", {
    dir <- tempfile()
    mt <- file.path(dir, "maintenancetool.app", "Contents", "MacOS", "maintenancetool")
    dir.create(dirname(mt), recursive = TRUE)
    file.create(mt)

    called <- NULL
    local_mocked_bindings(
        os_type = function() "macos",
        uninstall_eplus_qt = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    expect_identical(uninstall_eplus_macos("9.4", dir), 0L)
    expect_identical(called, list(ver = "9.4.0", dir = dir))
})

test_that("macOS installs without maintenance tools are removed directly", {
    dir <- fake_eplus_install(tempfile(), ver = "9.4")

    local_mocked_bindings(
        os_type = function() "macos",
        uninstall_eplus_qt = function(ver, dir) {
            abort("Qt uninstaller should not be used.")
        }
    )

    expect_identical(uninstall_eplus_macos("9.4", dir), 0L)
    expect_false(dir.exists(dir))
})

test_that("Windows Qt installations use the maintenance tool", {
    dir <- tempfile()
    dir.create(dir)
    file.create(file.path(dir, "maintenancetool.exe"))

    called <- NULL
    local_mocked_bindings(
        os_type = function() "windows",
        uninstall_eplus_qt = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        },
        uninstall_eplus_portable = function(ver, dir) {
            abort("Portable uninstaller should not be used.")
        }
    )

    expect_identical(uninstall_eplus_win("23.1", dir), 0L)
    expect_identical(called, list(ver = "23.1.0", dir = dir))
})

test_that("Windows installs without uninstallers are removed directly", {
    dir <- tempfile()
    dir.create(dir)

    called <- NULL
    local_mocked_bindings(
        os_type = function() "windows",
        uninstall_eplus_portable = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    expect_identical(uninstall_eplus_win("23.1", dir), 0L)
    expect_identical(called, list(ver = "23.1.0", dir = dir))
})

test_that("Linux installs without uninstall.sh are removed directly", {
    dir <- tempfile()
    dir.create(dir)

    called <- NULL
    local_mocked_bindings(
        uninstall_eplus_portable = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    expect_identical(uninstall_eplus_linux("23.1", dir), 0L)
    expect_identical(called, list(ver = "23.1.0", dir = dir))
})

test_that("Install EnergyPlus v9.0 and below", {
    skip_on_cran()
    skip_if_not_integration()
    skip_if_not(testthat:::on_ci())

    expect_equal(sort(as.character(avail_eplus())), sort(names(.globals$eplus)))

    if (is_avail_eplus("8.8")) {
        expect_error(install_eplus("8.8", local = TRUE))
    } else {
        install_eplus("8.8", local = TRUE)
    }
})

test_that("Install EnergyPlus v9.1 and above", {
    skip_on_cran()
    skip_if_not(testthat:::on_ci())

    expect_equal(sort(as.character(avail_eplus())), sort(names(.globals$eplus)))

    # test if patch on EnergyPlus v9.1 and above works
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        expect_equal(ignore_attr = TRUE,
            res <- install_eplus(LATEST_EPLUS_VER, local = TRUE),
            0L
        )
        installer <- attr(res, "installer")

        # can update EnergyPlus config
        expect_true(is_avail_eplus(LATEST_EPLUS_VER))

        # can uninstall EnergyPlus
        expect_equal(ignore_attr = TRUE, uninstall_eplus(LATEST_EPLUS_VER), 0L)

        # can remove EnergyPlus config
        expect_false(LATEST_EPLUS_VER %in% as.character(avail_eplus()))

        # still need latest EnergyPlus for testing transitions
        install_eplus_from_file(LATEST_EPLUS_VER, installer, TRUE)
        # refresh config database
        expect_s3_class(locate_eplus(), "numeric_version")
    }
})

# Verify platform asset names against the official v26.2 release inventory.
test_that("EnergyPlus v26.2 download URLs match platform assets", {
    download_url <- eplus_download_url
    platform <- new.env(parent = environment(download_url))
    environment(download_url) <- platform
    for (os in c("macos", "linux", "windows")) {
        for (arch in c("x86_64", "arm64")) {
            # Keep platform overrides local to this copy of the URL function.
            platform$os_type <- function() os
            platform$Sys.info <- function() c(machine = arch)
            platform$os_version <- function() "99.0"
            platform$linux_dist <- function() "ubuntu"
            suffix <- switch(
                os,
                macos = paste0(
                    "Darwin-",
                    if (arch == "arm64") "macOS14.0" else "macOS13.3",
                    "-",
                    arch
                ),
                linux = paste0("Linux-Ubuntu24.04-", arch),
                windows = paste0("Windows-", arch)
            )
            for (portable in c(FALSE, TRUE)) {
                ext <- if (portable) {
                    if (os == "windows") "zip" else "tar.gz"
                } else {
                    switch(os, macos = "dmg", linux = "sh", windows = "exe")
                }
                expect_equal(
                    basename(download_url("26.2.0", portable)),
                    paste0("EnergyPlus-26.2.0-4bd7a1f26f-", suffix, ".", ext)
                )
            }
        }
    }
    platform$Sys.info <- function() c(machine = "i386")
    expect_error(
        download_url("26.2.0"),
        "does not provide a Windows i386 non-portable installer"
    )
    expect_equal(
        basename(download_url("26.2.0", TRUE)),
        "EnergyPlus-26.2.0-4bd7a1f26f-Windows-i386.zip"
    )
})

# Enforce the shared i386 guard while retaining releases with portable archives.
test_that("Windows i386 installer availability follows release assets", {
    download_url <- eplus_download_url
    platform <- new.env(parent = environment(download_url))
    environment(download_url) <- platform
    platform$os_type <- function() "windows"
    platform$Sys.info <- function() c(machine = "i386")

    for (ver in c("24.2.0", "25.1.0", "25.2.0", "26.1.0", "26.2.0")) {
        expect_error(
            download_url(ver),
            paste0(
                "EnergyPlus v",
                ver,
                " does not provide a Windows i386 non-portable installer."
            ),
            fixed = TRUE
        )
        if (ver %in% c("24.2.0", "26.1.0")) {
            expect_error(
                download_url(ver, TRUE),
                paste0(
                    "EnergyPlus v",
                    ver,
                    " does not provide a Windows i386 portable installer."
                ),
                fixed = TRUE
            )
        } else {
            expect_match(
                basename(download_url(ver, TRUE)),
                "Windows-i386.zip",
                fixed = TRUE
            )
        }
    }
})
# vim: set fdm=marker:
