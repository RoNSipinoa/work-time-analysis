# 1. 필요한 패키지 설치 (최초 1회)
if (!require("shinylive")) install.packages("shinylive")
if (!require("httpuv")) install.packages("httpuv")
if (!require("showtext")) install.packages("showtext")

# 2. WASM으로 컴파일 (app 폴더 -> docs 폴더)
# docs 폴더는 GitHub Pages가 인식하는 기본 폴더 이름입니다.
shinylive::export(appdir = "app", destdir = "docs")

# 3. 로컬에서 미리보기 (제대로 구동되는지 확인)
# 실행 후 뜨는 주소를 브라우저에 입력해 보세요.
httpuv::runStaticServer("docs/", port = 8008)
