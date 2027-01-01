"""Persist model and speed preferences on each chat."""

import sqlalchemy as sa
from alembic import op

revision = "0011_chat_model_preferences"
down_revision = "0010_message_nuls"
branch_labels = None
depends_on = None


def upgrade() -> None:
    op.add_column("chats", sa.Column("model_override", sa.String(length=200)))
    op.add_column("chats", sa.Column("model_reasoning_effort", sa.String(length=200)))
    op.add_column("chats", sa.Column("model_service_tier", sa.String(length=32)))


def downgrade() -> None:
    op.drop_column("chats", "model_service_tier")
    op.drop_column("chats", "model_reasoning_effort")
    op.drop_column("chats", "model_override")
