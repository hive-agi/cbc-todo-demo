# The image holds the jar and the browser's script, both built before this file
# runs:
#
#   clojure -M:cljs -m cljs.main -d target/cljs/out -o target/cljs/app.js -O simple -c todo.app
#   clojure -T:build uber
#   docker build -t cbc-todo-demo .
FROM eclipse-temurin:21-jre

ARG SOURCE_REF=unknown
LABEL org.opencontainers.image.revision=$SOURCE_REF
LABEL org.opencontainers.image.description="A todo list whose decisions are generated from a specification and proven"
# todo.hosting answers it on /healthz.
ENV SOURCE_REF=$SOURCE_REF

WORKDIR /app
COPY target/todo-cbc.jar /app/todo-cbc.jar
COPY target/cljs/app.js /app/target/cljs/app.js

USER 1000:1000
EXPOSE 8080
ENTRYPOINT ["java", "-XX:MaxRAMPercentage=60.0", "-XX:+UseSerialGC", "-jar", "/app/todo-cbc.jar"]
