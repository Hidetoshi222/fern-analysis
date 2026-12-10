dir.create("data_raw", showWarnings = FALSE) #Never edit
dir.create("results", showWarnings = FALSE)

usethis::use_git_config(user.name = "Hidetoshi222", user.email = "hy0nezawa222@gmail.com")
usethis::git_sitrep("git", "user")
usethis::use_git()
