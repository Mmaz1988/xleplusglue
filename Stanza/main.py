"""The Stanza service: dependency parses as LiGER structures (see stanza_service.py)."""
import asyncio
import contextlib

from fastapi import FastAPI, HTTPException
from pydantic import BaseModel

import stanza_service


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


@app.get('/health')
def health():
    return {'status': 'running'}


@app.get('/models')
def models():
    return stanza_service.installed_models()


@app.post('/parse_to_liger')
def parse_to_liger(request: ParseRequest):
    try:
        return stanza_service.parse(request.sentenceId, request.sentence, request.model)
    except stanza_service.ParseError as error:
        raise HTTPException(status_code=422, detail=str(error))
