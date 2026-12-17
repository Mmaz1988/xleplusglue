"""The Stanza service: dependency parses as LiGER structures (see stanza_service.py)."""
import asyncio
import contextlib
import os
import sys

from fastapi import FastAPI, HTTPException
from fastapi.middleware.cors import CORSMiddleware
from pydantic import BaseModel

import stanza_service

try:
    from service_info import health as health_answer, quiet_health_log  # the image: copied next to this file
except ImportError:  # a checkout
    sys.path.append(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
    from Redis.service_info import health as health_answer, quiet_health_log


class ParseRequest(BaseModel):
    sentence: str
    model: str
    sentenceId: str = 'S1'


@contextlib.asynccontextmanager
async def lifespan(_: FastAPI):
    async def unload():
        while True:
            await asyncio.sleep(60)
            stanza_service.unload_idle()
    task = asyncio.create_task(unload())
    yield
    task.cancel()


app = FastAPI(lifespan=lifespan)
# Parses come through LiGER; only the client's status page asks here directly, for /health.
app.add_middleware(CORSMiddleware, allow_origins=['*'], allow_methods=['GET'])
quiet_health_log()


@app.get('/health')
def health():
    found = bool(stanza_service.installed_models())
    return health_answer({'models': found},
                         [] if found else ['No Stanza model is installed: run Stanza/setup_stanza.sh.'])


@app.get('/models')
def models():
    return stanza_service.installed_models()


@app.post('/parse_to_liger')
def parse_to_liger(request: ParseRequest):
    try:
        return stanza_service.parse(request.sentenceId, request.sentence, request.model)
    except stanza_service.ParseError as error:
        raise HTTPException(status_code=422, detail=str(error))
