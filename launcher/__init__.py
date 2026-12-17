"""Runs XLE+Glue without Docker: starts the services, waits until they answer, collects their
logs and stops them (docs/plans/INSTALLER_PLAN.md, Stage 7). The services know nothing of it:
they get the same environment variables as from Docker/docker-compose.yaml.

    python3 -m launcher --data <folder>        (from the repo root)
"""
