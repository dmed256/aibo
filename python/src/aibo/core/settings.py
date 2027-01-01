import os
import tomllib
from functools import lru_cache
from pathlib import Path

from pydantic import BaseModel, ConfigDict, Field, field_validator
from sqlalchemy.ext.asyncio import AsyncSession

from aibo.common.constants import Env
from aibo.db.models.workspace_model import ModelSettingsModel


class LocalModelDefaults(BaseModel):
    title_model: str | None = Field(default=None, max_length=200)
    service_tiers: dict[str, str] = Field(default_factory=dict)


@lru_cache(maxsize=1)
def _local_defaults(directory: str) -> LocalModelDefaults:
    """Keep installation-specific model IDs out of the distributed defaults."""
    try:
        with (Path(directory) / "model-defaults.toml").open("rb") as config:
            return LocalModelDefaults(**tomllib.load(config))
    except FileNotFoundError:
        return LocalModelDefaults()


def default_service_tier(model: str) -> str | None:
    tiers = _local_defaults(Env.get().CACHE_DIR).service_tiers
    return next(
        (tier for suffix, tier in tiers.items() if model.endswith(suffix)), None
    )


class ModelSettings(BaseModel):
    model_config = ConfigDict(extra="forbid")
    manager_model: str | None = Field(default=None, max_length=200)
    bot_model: str | None = Field(default=None, max_length=200)
    title_model: str | None = Field(default=None, max_length=200)

    manager_model_reasoning_effort: str | None = Field(default=None, max_length=200)
    bot_model_reasoning_effort: str | None = Field(default=None, max_length=200)
    title_model_reasoning_effort: str | None = Field(default="low", max_length=200)

    @field_validator(
        "manager_model",
        "bot_model",
        "title_model",
        "manager_model_reasoning_effort",
        "bot_model_reasoning_effort",
        "title_model_reasoning_effort",
    )
    @classmethod
    def normalize(cls, value: str | None) -> str | None:
        return (value.strip() or None) if value is not None else None


async def get_models(db: AsyncSession) -> ModelSettings:
    row = await db.get(ModelSettingsModel, 1)
    if row:
        return ModelSettings(**row.models)
    return ModelSettings(title_model=_local_defaults(Env.get().CACHE_DIR).title_model)


@lru_cache(maxsize=1)
def _configured_model(path: Path, mtime_ns: int) -> str | None:
    with path.open("rb") as config:
        model = tomllib.load(config).get("model")
    return model if isinstance(model, str) else None


def default_models(settings: ModelSettings) -> dict[str, str | None]:
    """Display the role defaults without starting Codex on sidebar refresh."""
    path = Path(os.environ.get("CODEX_HOME", "~/.codex")).expanduser() / "config.toml"
    try:
        fallback = _configured_model(path, path.stat().st_mtime_ns)
    except (OSError, ValueError):
        fallback = None
    return {
        "manager": settings.manager_model or fallback,
        "bot": settings.bot_model or fallback,
    }


async def save_models(db: AsyncSession, models: ModelSettings) -> None:
    await db.merge(ModelSettingsModel(id=1, models=models.model_dump()))
    await db.commit()
